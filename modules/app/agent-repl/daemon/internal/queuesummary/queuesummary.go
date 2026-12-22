// Package queuesummary composes the merge queue summary
// (agentrepl.v1.GetMergeQueueSummary): plain text an owner reads on a phone,
// one fact per line with a blank line between every two lines, no table and no
// markdown. It is THE ONE PLACE the text is assembled; the daemon's rpc
// gathers the facts and the CLI prints the text it is answered.
package queuesummary

import (
	"cmp"
	"context"
	"fmt"
	"math"
	"slices"
	"strings"
	"time"

	"agent-repld/internal/merge"
	"agent-repld/internal/metricsquery"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/wsm"
)

// recentLandings is how many of the window's last landings the summary lists.
const recentLandings = 3

// maxNames is how many failing suites or conflicted files a line names before
// it counts the rest.
const maxNames = 3

// Queue is one repository's queue and the landings of its window.
type Queue struct {
	// Facts are the queue's facts now.
	Facts merge.SummaryFacts
	// Landings are the repository's landings in the window.
	Landings merge.LandingsWindow
}

// Input is everything the text is composed from.
type Input struct {
	// Now is the instant the facts were read.
	Now time.Time
	// Window is the history window, ending Now.
	Window time.Duration
	// Scoped reports that the summary covers one repository, whose timings
	// the store cannot tell from the others'.
	Scoped bool
	// Queues are the queues covered, in registry order.
	Queues []Queue
	// Timings are the metrics store's figures for the window.
	Timings Timings
	// TimingsErr is why Timings could not be read, nil otherwise.
	TimingsErr error
}

// Render composes the summary text of IN.
func Render(in Input) string {
	var lines []string
	for _, q := range in.Queues {
		lines = append(lines, queueLines(in, q)...)
	}
	lines = append(lines, timingLines(in)...)
	return strings.Join(lines, "\n\n") + "\n"
}

// queueLines are the lines of one repository's queue, headed by its name when
// the summary covers several.
func queueLines(in Input, q Queue) []string {
	var lines []string
	f := q.Facts
	if len(in.Queues) > 1 {
		lines = append(lines, "Repository: "+f.Status.Repository.Name)
	}
	lines = append(lines, queueState(in.Now, f)...)
	lines = append(lines, waitingLines(f)...)
	lines = append(lines, activeLines(in.Now, f)...)
	lines = append(lines, "Merge queue lead: "+leadState(f.Status.DeployCheck))
	lines = append(lines, landingLines(in, q)...)
	lines = append(lines, offQueueLines(in.Now, f)...)
	lines = append(lines, estimateLines(in, f)...)
	return lines
}

// queueState says whether the queue runs, who paused it, and the deploy hold.
func queueState(now time.Time, f merge.SummaryFacts) []string {
	state := "Queue: running"
	if f.Status.DeployCheck != nil {
		state += ", held for a deploy check"
	}
	if p := f.Pause; p != nil {
		state = "Queue: paused" + pauser(p.By)
		if !p.At.IsZero() {
			state += ", " + ago(now, p.At)
		}
		if p.Hard {
			state += ", hard stop"
		}
		if p.ToLand {
			state += ", to land a change"
		}
	}
	lines := []string{state}
	if h := f.DeployHold; h.Held {
		lines = append(lines, fmt.Sprintf("Deploy hold: standing %s, %d %s skipped", ago(now, h.Since), h.Skipped, plural(h.Skipped, "deploy", "deploys")))
	}
	return lines
}

// pauser says who paused a queue, and why when the host did.
func pauser(by wsm.MergeQueuePauser) string {
	switch by.Kind {
	case wsm.MergeQueuePauserUser:
		return " by the user"
	case wsm.MergeQueuePauserWorkspace:
		return " by workspace " + by.Name
	case wsm.MergeQueuePauserHost:
		return " by the host, which could not " + by.Cause
	}
	return ""
}

// waitingLines are the merges waiting in line, in order, each with its marks,
// and the merges out of line for a repair.
func waitingLines(f merge.SummaryFacts) []string {
	var waiting, repairing []merge.SummaryEntry
	for _, e := range f.Entries {
		switch {
		case e.Out:
			repairing = append(repairing, e)
		case !e.Member.Started:
			waiting = append(waiting, e)
		}
	}
	var lines []string
	if len(waiting) > 0 {
		lines = append(lines, fmt.Sprintf("Waiting: %d %s", len(waiting), plural(len(waiting), "merge", "merges")))
	}
	for i, e := range waiting {
		line := fmt.Sprintf("%d. %s", i+1, e.Member.Name)
		var marks []string
		if e.Member.Front {
			marks = append(marks, "front-placed")
		}
		if e.WaitsOnName != "" {
			marks = append(marks, "waiting behind "+e.WaitsOnName)
		}
		if e.ColdGated {
			marks = append(marks, "parked at a cold gate")
		}
		if len(marks) > 0 {
			line += " (" + strings.Join(marks, ", ") + ")"
		}
		lines = append(lines, line)
	}
	for _, e := range repairing {
		lines = append(lines, fmt.Sprintf("Out of line, repairing: %s", e.Member.Name))
	}
	return lines
}

// stepWords says a merge's step as the summary names it.
func stepWords(step footer.MergeStep) string {
	switch step {
	case footer.StepTesting, footer.StepTestingFix:
		return "test gate"
	case footer.StepRebasing:
		return "rebase"
	case footer.StepCommitting:
		return "landing"
	case footer.StepPreDeploy, footer.StepDeploying, footer.StepPostDeploy, footer.StepDeployingFix:
		return "deploy"
	case footer.StepFixing:
		return "fixing tests"
	}
	return step.Words()
}

// activeLines are the merge running now: its branch, its time, its step, its
// repairs and the version it will tag, and the landed merge still deploying.
func activeLines(now time.Time, f merge.SummaryFacts) []string {
	var lines []string
	if d := f.Status.Deploying; d != nil {
		lines = append(lines, fmt.Sprintf("Deploying: %s landed, its deploy check is owed", d.Name))
	}
	a := f.Active
	if a == nil {
		return lines
	}
	line := fmt.Sprintf("Active: %s on %s", a.Member.Name, a.Member.Branch)
	if !a.ActiveSince.IsZero() {
		line += ", active " + duration(now.Sub(a.ActiveSince))
	}
	lines = append(lines, line, "Step: "+stepWords(a.Member.Step))
	if a.FixAttempts > 0 {
		lines = append(lines, fmt.Sprintf("Repairs: %d fixing %s%s", a.FixAttempts, plural(a.FixAttempts, "round", "rounds"), failedNames("failing", a.FailingSuites)))
	}
	if a.ConflictAttempts > 0 {
		lines = append(lines, fmt.Sprintf("Repairs: %d conflict %s%s", a.ConflictAttempts, plural(a.ConflictAttempts, "round", "rounds"), failedNames("conflicted", a.ConflictFiles)))
	}
	switch {
	case a.NextVersion != "":
		lines = append(lines, "Will tag version "+a.NextVersion)
	case a.VersionErr != nil:
		lines = append(lines, fmt.Sprintf("Will move the %s version, but the next tag could not be read: %v", a.Version.Part, a.VersionErr))
	}
	return lines
}

// failedNames says what a repair was for, at most maxNames of them.
func failedNames(what string, names []string) string {
	if len(names) == 0 {
		return ""
	}
	shown := names
	if len(shown) > maxNames {
		shown = shown[:maxNames]
	}
	text := ", " + what + " " + strings.Join(shown, ", ")
	if rest := len(names) - len(shown); rest > 0 {
		text += fmt.Sprintf(" and %d more", rest)
	}
	return text
}

// leadState says what the merge queue lead is doing.
func leadState(m *merge.OwedDeployCheck) string {
	if m == nil {
		return "idle"
	}
	switch m.Stage {
	case merge.CheckRollingOut, merge.CheckAssessing:
		return "checking"
	case merge.CheckFixing:
		return "fixing"
	case merge.CheckEscalated:
		return "escalated"
	}
	panic(fmt.Sprintf("queuesummary: the deploy check stands at stage %d, which the summary does not name", m.Stage))
}

// landingLines are the window's landings: how many, and the last few with
// their version and duration.
func landingLines(in Input, q Queue) []string {
	landed := q.Landings.ThroughQueue
	lines := []string{fmt.Sprintf("Landed in the last %s: %d", duration(in.Window), len(landed))}
	start := max(0, len(landed)-recentLandings)
	for i := len(landed) - 1; i >= start; i-- {
		l := landed[i]
		line := "Landed: " + l.WorkspaceName
		if l.Version != "" {
			line += ", version " + l.Version
		}
		if l.Duration > 0 {
			line += ", took " + duration(l.Duration)
		}
		lines = append(lines, line+", "+ago(in.Now, l.LandedAt))
	}
	return lines
}

// offQueueLines are the merges that left the queue without landing.
func offQueueLines(now time.Time, f merge.SummaryFacts) []string {
	var lines []string
	for _, m := range f.Status.OffQueue {
		lines = append(lines, fmt.Sprintf("Left the queue without landing: %s, %s, %s. Requeue or discard it.", m.Name, causeWords(m.Cause), ago(now, m.LeftAt)))
	}
	return lines
}

// estimateLines estimates when the last waiting merge lands: the window's
// average run time for every merge ahead of it and itself, less what the
// active merge has already run.
func estimateLines(in Input, f merge.SummaryFacts) []string {
	waiting := 0
	for _, e := range f.Entries {
		if !e.Out && !e.Member.Started {
			waiting++
		}
	}
	average := in.Timings.AvgRunning
	if waiting == 0 || average <= 0 {
		return nil
	}
	ahead := waiting
	var elapsed time.Duration
	if a := f.Active; a != nil {
		ahead++
		if !a.ActiveSince.IsZero() {
			elapsed = in.Now.Sub(a.ActiveSince)
		}
	}
	remaining := max(time.Duration(ahead)*average-elapsed, 0)
	return []string{fmt.Sprintf("Estimate: the last waiting merge lands in about %s", duration(remaining))}
}

// timingLines are the metrics store's figures of the window, or the line that
// says they could not be read.
func timingLines(in Input) []string {
	if in.TimingsErr != nil {
		return []string{fmt.Sprintf("Failure and timing figures are unavailable: the metrics store could not be read: %v", in.TimingsErr)}
	}
	t := in.Timings
	window := duration(in.Window)
	var lines []string
	for _, c := range t.Failed {
		lines = append(lines, fmt.Sprintf("Failed in the last %s: %d, %s", window, c.Count, causeWords(c.Cause)))
	}
	for _, c := range t.Left {
		lines = append(lines, fmt.Sprintf("Evicted in the last %s: %d, %s", window, c.Count, causeWords(c.Cause)))
	}
	if t.AvgTotal > 0 {
		line := "Enqueue to landing: average " + duration(t.AvgTotal)
		if t.SlowestTotal > 0 {
			line += ", slowest under " + duration(t.SlowestTotal)
		}
		lines = append(lines, line)
	}
	if t.AvgGate > 0 {
		lines = append(lines, "Test gate: average "+duration(t.AvgGate))
	}
	if in.Scoped && len(lines) > 0 {
		lines = append(lines, "Failure and timing figures count every repository.")
	}
	return lines
}

// causeWords says in a few words why a merge failed or left a queue.
func causeWords(cause string) string {
	switch cause {
	case "failed":
		return "its gate or its landing failed"
	case "pick_failed":
		return "its pick failed"
	case "restart_failed":
		return "a restart left it unable to run"
	case "enqueue_failed":
		return "it failed before it was put in line (its enqueue compaction, its finish or its wait)"
	case "finish_failed":
		return "its finish failed"
	case "evicted":
		return "taken off the queue"
	case "dequeued":
		return "its slot was released"
	case "prompt_step_aside":
		return "it stepped aside for a prompt its workspace was sent"
	case "closed_over_unfinished_work":
		return "its workspace was closed over it"
	case "gave_up":
		return "its agent gave it up"
	case "ahead_did_not_land":
		return "the merge ahead of it did not land"
	case "daemon_shutdown":
		return "the daemon shut down under it"
	case "hidden_at_cold_gate":
		return "hidden at its cold gate"
	}
	return strings.ReplaceAll(cause, "_", " ")
}

// Count is how many merges left or failed for one cause.
type Count struct {
	Cause string
	Count int
}

// Timings are the metrics store's figures of a window. Every duration is zero
// when the store holds none.
type Timings struct {
	// Failed are the merges that failed, by cause.
	Failed []Count
	// Left are the merges that left a queue unlanded and not failed
	// (evicted, dequeued, given up), by cause.
	Left []Count
	// AvgTotal and SlowestTotal are the landed merges' enqueue-to-landing
	// time: the average, and the bound of the slowest histogram bucket.
	AvgTotal, SlowestTotal time.Duration
	// AvgRunning is the landed merges' average time running.
	AvgRunning time.Duration
	// AvgGate is the average test gate round.
	AvgGate time.Duration
}

// ReadTimings reads a window's TIMINGS from READER. Every query is answered or
// the read fails: a figure the store did not answer is never told as zero.
func ReadTimings(ctx context.Context, reader metricsquery.Reader, window time.Duration) (Timings, error) {
	w := fmt.Sprintf("%ds", int(window.Seconds()))
	var t Timings
	changes, err := reader.Query(ctx, `sum by (change,cause) (increase_pure(agentrepl_merge_queue_changes_total{change=~"failed|dequeued"}[`+w+`]))`)
	if err != nil {
		return Timings{}, err
	}
	for _, s := range changes {
		count := int(math.Round(s.Value))
		if count == 0 {
			continue
		}
		c := Count{Cause: s.Labels["cause"], Count: count}
		if s.Labels["change"] == "failed" {
			t.Failed = append(t.Failed, c)
		} else {
			t.Left = append(t.Left, c)
		}
	}
	sortCounts(t.Failed)
	sortCounts(t.Left)
	average := func(sum, count string) (time.Duration, error) {
		samples, err := reader.Query(ctx, `sum(increase_pure(`+sum+`[`+w+`])) / sum(increase_pure(`+count+`[`+w+`]))`)
		if err != nil {
			return 0, err
		}
		return seconds(samples), nil
	}
	if t.AvgTotal, err = average(`agentrepl_merge_seconds_sum{span="total",outcome="landed"}`, `agentrepl_merge_seconds_count{span="total",outcome="landed"}`); err != nil {
		return Timings{}, err
	}
	if t.AvgRunning, err = average(`agentrepl_merge_seconds_sum{span="running",outcome="landed"}`, `agentrepl_merge_seconds_count{span="running",outcome="landed"}`); err != nil {
		return Timings{}, err
	}
	if t.AvgGate, err = average(`agentrepl_merge_round_seconds_sum{round="tests"}`, `agentrepl_merge_round_seconds_count{round="tests"}`); err != nil {
		return Timings{}, err
	}
	slowest, err := reader.Query(ctx, `histogram_quantile(1, sum by (le) (increase_pure(agentrepl_merge_seconds_bucket{span="total",outcome="landed"}[`+w+`])))`)
	if err != nil {
		return Timings{}, err
	}
	t.SlowestTotal = seconds(slowest)
	return t, nil
}

// sortCounts orders counts most first, then by cause.
func sortCounts(counts []Count) {
	slices.SortFunc(counts, func(a, b Count) int {
		return cmp.Or(cmp.Compare(b.Count, a.Count), cmp.Compare(a.Cause, b.Cause))
	})
}

// seconds is the one sample of an instant query as a duration, zero when the
// store holds no sample or the figure is not a finite positive number (a
// division by no merges is NaN, a bucket bound past the last is +Inf).
func seconds(samples []metricsquery.Sample) time.Duration {
	if len(samples) != 1 {
		return 0
	}
	v := samples[0].Value
	if math.IsNaN(v) || math.IsInf(v, 0) || v <= 0 {
		return 0
	}
	return time.Duration(v * float64(time.Second))
}

// duration says D in its two largest units, rounded to the second: 45s, 12m,
// 1h5m, 2d3h.
func duration(d time.Duration) string {
	d = d.Round(time.Second)
	switch {
	case d < time.Minute:
		return fmt.Sprintf("%ds", int(d.Seconds()))
	case d < time.Hour:
		return fmt.Sprintf("%dm", int(d.Minutes()))
	case d < 24*time.Hour:
		return unitPair(int(d.Hours()), "h", int(d.Minutes())%60, "m")
	}
	return unitPair(int(d.Hours())/24, "d", int(d.Hours())%24, "h")
}

// unitPair spells a leading unit and its remainder, leaving a zero remainder
// out.
func unitPair(lead int, leadUnit string, rest int, restUnit string) string {
	if rest == 0 {
		return fmt.Sprintf("%d%s", lead, leadUnit)
	}
	return fmt.Sprintf("%d%s%d%s", lead, leadUnit, rest, restUnit)
}

// ago says how long before NOW the instant AT was.
func ago(now, at time.Time) string {
	return duration(now.Sub(at)) + " ago"
}

// plural picks the noun for COUNT.
func plural(count int, one, many string) string {
	if count == 1 {
		return one
	}
	return many
}
