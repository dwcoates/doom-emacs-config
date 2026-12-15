package harness

import (
	"agentrepl/logging/sockethold"
	"bufio"
	"bytes"
	"context"
	"encoding/base64"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"sort"
	"strings"
	"sync"
	"testing"
	"time"

	"agentrepl/logging"
	workspacev1 "agentrepl/proto/workspace/v1"
	"agentrepl/testrun/testenv"

	"agent-repld/integration/grantedclock"

	"google.golang.org/protobuf/proto"
)

// LogRecord is one JSONL record from a daemon log sink, per
// logging-contract.md.
type LogRecord struct {
	Timestamp string         `json:"timestamp"`
	Runtime   string         `json:"runtime"`
	Level     string         `json:"level"`
	Verbosity string         `json:"verbosity"`
	PID       int            `json:"pid"`
	Operation string         `json:"operation"`
	Message   string         `json:"message"`
	Context   map[string]any `json:"context"`

	// THE PROMOTED IDENTITY FIELDS (internal/dlog/record.go's reservedKeys).
	// The contract requires every identifier to live in its OWN top-level
	// field and never only inside context, so a test that joins two runtimes'
	// records on one session reads them here rather than out of Context,
	// where dlog deliberately does not leave them.
	WorkspaceDir       string `json:"workspace_dir"`
	WorkspaceID        string `json:"workspace_id"`
	AgentReplSessionID string `json:"agent_repl_session_id"`
	ClaudeSessionID    string `json:"claude_session_id"`
	RequestID          string `json:"request_id"`

	// Raw is the line as written, for the assertions that care about shape.
	Raw string `json:"-"`
}

// TimestampPattern is the timestamp shape every record carries.
var TimestampPattern = regexp.MustCompile(`^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(\.\d+)?(Z|[+-]\d{2}:\d{2})$`)

// RunLogPath is the size-rotated run log shared across process restarts.
func (d *Daemon) RunLogPath() string {
	return filepath.Join(d.StateDir, "logs", "daemon.run.log")
}

// ChessboardRunLogPath is the chess board service's run log, under the state
// root.
func (d *Daemon) ChessboardRunLogPath() string {
	return filepath.Join(d.StateDir, "logs", "chessboard.run.log")
}

// WifiRunLogPath is the persistent-wifi service's run log, under the state
// root's logs directory beside the daemon's.
func (d *Daemon) WifiRunLogPath() string {
	return filepath.Join(d.StateDir, "logs", "persistent-wifi.run.log")
}

// WifiRunLog reads every record the persistent-wifi service wrote to its run
// log. The service outlives the daemons over its state root, so unlike the
// daemon's run log it is not scoped to one process.
func (d *Daemon) WifiRunLog() []LogRecord {
	d.t.Helper()
	if _, err := os.Stat(d.WifiRunLogPath()); err != nil {
		return nil
	}
	return readLog(d.t, d.WifiRunLogPath())
}

// ResourcesRunLogPath is the Resource Manager's run log, under the state
// root's logs directory beside the daemon's.
func (d *Daemon) ResourcesRunLogPath() string {
	return filepath.Join(d.StateDir, "logs", "resources.run.log")
}

// ResourcesRunLog reads every record the Resource Manager wrote to its run
// log. The service outlives the daemons over its state root, so unlike the
// daemon's run log it is not scoped to one process.
func (d *Daemon) ResourcesRunLog() []LogRecord {
	d.t.Helper()
	if _, err := os.Stat(d.ResourcesRunLogPath()); err != nil {
		return nil
	}
	return readLog(d.t, d.ResourcesRunLogPath())
}

// WorkspaceLogPath is one of a workspace's per-workspace log sinks
// ("daemon", "shim", "webapp", "sidecar").
func WorkspaceLogPath(workspaceDir, sink string) string {
	return filepath.Join(workspaceDir, ".claude", "emacs", sink+".log")
}

// RunLog reads every record THIS daemon process wrote to the shared run log.
// The pid filter keeps a restarted daemon from inheriting its predecessor's
// warnings and from satisfying an await with an older process's record.
func (d *Daemon) RunLog() []LogRecord {
	d.t.Helper()
	var out []LogRecord
	for _, record := range readLog(d.t, d.RunLogPath()) {
		if record.PID == d.PID() {
			out = append(out, record)
		}
	}
	return out
}

// WorkspaceLog reads a workspace's own log sink.
func (d *Daemon) WorkspaceLog(workspaceDir, sink string) []LogRecord {
	d.t.Helper()
	return readLog(d.t, WorkspaceLogPath(workspaceDir, sink))
}

// AwaitLogRecord waits for a record satisfying the predicate in a log file.
// The shared run log is additionally scoped to this daemon's pid so a restart
// cannot satisfy an await with its predecessor's record.
func (d *Daemon) AwaitLogRecord(path string, what string, pred func(LogRecord) bool) LogRecord {
	d.t.Helper()
	d.refuseSharedRunLog(path, what)
	return d.awaitLogRecordIn(path, what, pred)
}

// awaitLogRecordIn is AwaitLogRecord without the shared-run-log refusal, for
// the waiters that scope the run log themselves.
func (d *Daemon) awaitLogRecordIn(path, what string, pred func(LogRecord) bool) LogRecord {
	d.t.Helper()
	wait, cancelWait := d.waitCtx()
	defer cancelWait()
	own := filepath.Clean(path) == filepath.Clean(d.RunLogPath())
	return awaitLogRecord(d.t, wait, path, what, func(r LogRecord) bool {
		return (!own || r.PID == d.PID()) && pred(r)
	})
}

// AwaitLogRecordWithin is AwaitLogRecord bounded by BOUND instead of one
// daemon wait, for a record whose arrival waits on something other than this
// daemon -- a child process's own boot -- and so on that thing's measured
// bound. It is still a child of the daemon's whole-run budget.
func (d *Daemon) AwaitLogRecordWithin(path, what string, bound time.Duration, pred func(LogRecord) bool) LogRecord {
	d.t.Helper()
	d.refuseSharedRunLog(path, what)
	wait, cancelWait := grantedclock.WithBound(d.ctx, bound)
	defer cancelWait()
	own := filepath.Clean(path) == filepath.Clean(d.RunLogPath())
	return awaitLogRecord(d.t, wait, path, what, func(r LogRecord) bool {
		return (!own || r.PID == d.PID()) && pred(r)
	})
}

// AwaitLogRecordAfter waits for a record satisfying pred that comes AFTER, in
// the log's own order, a record satisfying after. The log is read from its
// start on every poll, so an await keyed on pred alone is satisfied by a
// matching record written before the event the caller meant to follow; this
// one only accepts records past the first anchor. Not for the shared run log,
// whose pid scoping AwaitLogRecord owns.
func (d *Daemon) AwaitLogRecordAfter(path, what string, after, pred func(LogRecord) bool) LogRecord {
	d.t.Helper()
	d.refuseSharedRunLog(path, what)
	wait, cancelWait := d.waitCtx()
	defer cancelWait()
	return awaitLogRecordAfter(d.t, wait, path, what, after, pred)
}

// AwaitRunLogRecordFromAnyProcess waits for a run-log record written by ANY
// process on this daemon's state root -- a handover successor's included,
// which AwaitLogRecord's own-pid filter skips.
func (d *Daemon) AwaitRunLogRecordFromAnyProcess(what string, pred func(LogRecord) bool) LogRecord {
	d.t.Helper()
	d.refuseSharedRunLog(d.RunLogPath(), what)
	wait, cancelWait := d.waitCtx()
	defer cancelWait()
	return awaitLogRecord(d.t, wait, d.RunLogPath(), what, pred)
}

// A VIEW'S RUN LOG IS EVERY PARALLEL TEST'S. A view shares its owner's
// process, so the run log holds the records of every test on that process,
// and a wait whose predicate names an operation and context fields but not
// the test's own workspace is satisfied by another test's record, early.
// Observed 2026-11-22: a canonical-daemon case matched another case's
// daemon.health.close_on_edge record 8s before its own and read the health
// before its link was restored. A view therefore never waits on the run log
// through the path-taking waiters; it waits through AwaitOwnRunLogRecord,
// which offers pred only the records the view Owns, or through
// AwaitUnscopedRunLogRecord for a record that names no workspace at all.

// refuseSharedRunLog fails the test of a view that asks a path-taking waiter
// to read the shared run log.
func (d *Daemon) refuseSharedRunLog(path, what string) {
	d.t.Helper()
	if d.view && filepath.Clean(path) == filepath.Clean(d.RunLogPath()) {
		d.t.Fatalf("harness: waiting for %s in the run log of a shared daemon; it holds every parallel test's records, so wait through AwaitOwnRunLogRecord (a record naming this test's workspace) or AwaitUnscopedRunLogRecord (a record naming none)", what)
	}
}

// AwaitUnscopedRunLogRecord waits for a run-log record that names no
// workspace, among this daemon process's records: a daemon-wide act (a
// refused stream open, a boot record, a registration refusal). A record that
// does name a workspace is never offered to pred, so no case's
// workspace-bound record can end the wait. A sibling case on a shared daemon
// may write a daemon-wide record of the same shape, so a case asserts only
// what holds of every such record.
func (d *Daemon) AwaitUnscopedRunLogRecord(what string, pred func(LogRecord) bool) LogRecord {
	d.t.Helper()
	return d.awaitLogRecordIn(d.RunLogPath(), what, func(r LogRecord) bool {
		return recordKey(r) == "" && pred(r)
	})
}

// awaitLogRecord waits for the first record pred accepts in path, failing t
// when wait ends first.
func awaitLogRecord(t testing.TB, wait context.Context, path, what string, pred func(LogRecord) bool) LogRecord {
	t.Helper()
	return awaitLogRecordAfter(t, wait, path, what, func(LogRecord) bool { return true }, pred)
}

// awaitLogRecordAfter waits for the first record pred accepts in path among
// the records from the first one after accepts onward (that anchor included,
// so an anchor that is itself the awaited record is found), failing t when
// wait ends first. Each look, at every change the kernel reports to the log,
// re-reads it from its start and re-finds the anchor, so the order judged is
// always the file's own.
func awaitLogRecordAfter(t testing.TB, wait context.Context, path, what string, after, pred func(LogRecord) bool) LogRecord {
	t.Helper()
	var found LogRecord
	var looks lookCount
	check := func() bool {
		looks.note(time.Now())
		anchored := false
		for _, r := range readLog(t, path) {
			if !anchored && after(r) {
				anchored = true
			}
			if anchored && pred(r) {
				found = r
				return true
			}
		}
		return false
	}
	if !awaitChange(t, wait, check, followLog(path)) {
		records := readLog(t, path)
		t.Fatalf("waiting for %s in %s: %v\n%s; %s\n%s", what, path, grantedclock.Explain(wait), anchorAccount(records, after, pred), looks, logTail(records, failureTailRecords))
	}
	return found
}

// lookCount counts the looks a log wait took, each at a change the kernel
// reported, and when the last one ran. A failed wait whose awaited record is
// in the log says by it whether the wait never looked after the record was
// written (no change was reported to it) or looked and passed it over.
type lookCount struct {
	n    int
	last time.Time
}

func (c *lookCount) note(at time.Time) {
	c.n++
	c.last = at
}

func (c lookCount) String() string {
	if c.n == 0 {
		return "the log was never read"
	}
	return fmt.Sprintf("the log was read %d times, the last at %s", c.n, c.last.UTC().Format("15:04:05.000000"))
}

// anchorAccount says, for a failed ordered wait, whether its anchor was ever
// written and where the awaited records stood relative to it: an anchor
// written early scrolls out of the tail a failure prints, and without this a
// wait that never saw its anchor reads the same as one whose awaited record
// never came.
func anchorAccount(records []LogRecord, after, pred func(LogRecord) bool) string {
	anchor := -1
	var matches []int
	for i, r := range records {
		if anchor < 0 && after(r) {
			anchor = i
		}
		if pred(r) {
			matches = append(matches, i)
		}
	}
	first := matches
	if len(first) > 5 {
		first = first[:5]
	}
	if anchor < 0 {
		return fmt.Sprintf("the anchor was never written in %d records; %d awaited-shape records were (first at indexes %v)", len(records), len(matches), first)
	}
	at := records[anchor]
	return fmt.Sprintf("the anchor is record %d of %d (%s %s %q); %d awaited-shape records, first at indexes %v",
		anchor, len(records), at.Timestamp, at.Operation, at.Message, len(matches), first)
}

// failureTailRecords is how many of the awaited log's last records a failed
// wait prints.
const failureTailRecords = 40

// logTail renders the last n records at info or above, oldest first, one line
// each with its context, and says how many debug records it passed over.
//
// A FAILED WAIT CARRIES THE LOG IT WAITED ON. The log lives in the test's temp
// directory, which is deleted when the test ends, so a failure that named only
// the path left nothing to diagnose from: on 2026-09-28 a reconciliation wait
// timed out under a loaded machine and the record of what the daemon did
// instead was gone with the directory. DEBUG IS PASSED OVER because it is the
// per-item detail a loop writes every few milliseconds: a handover wait's last
// 40 records were all one poller's durable-state reads, and the decision that
// mattered had scrolled out of them.
func logTail(records []LogRecord, n int) string {
	if len(records) == 0 {
		return "the log held no records"
	}
	var kept []LogRecord
	for _, r := range records {
		if !strings.EqualFold(r.Level, "debug") {
			kept = append(kept, r)
		}
	}
	skipped := len(records) - len(kept)
	start := max(len(kept)-n, 0)
	var b strings.Builder
	fmt.Fprintf(&b, "last %d of %d records at info or above (%d debug records not shown):", len(kept)-start, len(kept), skipped)
	for _, r := range kept[start:] {
		fmt.Fprintf(&b, "\n  %s %s %s: %s", r.Timestamp, r.Level, r.Operation, r.Message)
		if len(r.Context) != 0 {
			context, err := json.Marshal(r.Context)
			if err != nil {
				fmt.Fprintf(&b, " (context unrenderable: %v)", err)
				continue
			}
			fmt.Fprintf(&b, " %s", context)
		}
	}
	return b.String()
}

// AwaitRunLogOperation waits for a run-log record with an exact operation.
func (d *Daemon) AwaitRunLogOperation(operation string) LogRecord {
	d.t.Helper()
	return d.awaitLogRecordIn(d.RunLogPath(), "operation "+operation, func(r LogRecord) bool {
		return r.PID == d.PID() && r.Operation == operation
	})
}

// AwaitOwnRunLogRecord waits for a run-log record this Daemon answers for
// (Owns) that matches pred: on a view, one naming a workspace the case
// claimed, so another case's record on the shared daemon never ends the wait.
func (d *Daemon) AwaitOwnRunLogRecord(what string, pred func(LogRecord) bool) LogRecord {
	d.t.Helper()
	return d.awaitLogRecordIn(d.RunLogPath(), what, func(r LogRecord) bool { return d.Owns(r) && pred(r) })
}

// OwnRunLog is every run-log record of this process this Daemon answers for
// (Owns).
func (d *Daemon) OwnRunLog() []LogRecord {
	d.t.Helper()
	var out []LogRecord
	for _, r := range d.RunLog() {
		if d.Owns(r) {
			out = append(out, r)
		}
	}
	return out
}

// AwaitWorkspaceLogOperation waits for a workspace-log record by operation.
func (d *Daemon) AwaitWorkspaceLogOperation(workspaceDir, operation string) LogRecord {
	d.t.Helper()
	return d.AwaitLogRecord(WorkspaceLogPath(workspaceDir, "daemon"), "operation "+operation, func(r LogRecord) bool {
		return r.Operation == operation
	})
}

// ReadLog reads every record from an arbitrary log file, including all process
// generations in the shared run log when a restart-history assertion needs
// them together.
func ReadLog(t testing.TB, path string) []LogRecord { return readLog(t, path) }

// readLog reads a log file that is being APPENDED TO WHILE IT IS READ, which is
// what makes the newline the boundary rather than an incidental separator.
//
// A RECORD IS A LINE ONLY ONCE ITS NEWLINE IS THERE. Every caller here polls a
// live daemon's own sink, so a read can land in the middle of one `write(2)`
// and see the record so far. `bufio.Scanner` hands that back as an ordinary
// token -- it cannot say whether the last one ended at a newline -- so the
// reader failed the test on a line that was merely still arriving:
// `TestMcpServerHealths` died 50ms into its run on
// `"message":"no intent manif`, a boot record the daemon was in the middle of
// writing. Splitting on the newline ourselves is what tells an UNTERMINATED
// TAIL apart from a malformed record.
//
// THE ERROR HANDLING IS NOT WEAKENED BY THAT, and this is the point: a line
// that HAS its newline and does not parse is still a fatal defect in the log,
// exactly as before. Only the unterminated remainder after the final newline
// is skipped, and the next poll reads it whole.
//
// IT READS ONLY WHAT WAS APPENDED SINCE ITS LAST READ OF THE FILE. Every
// await polls a growing sink, and decoding the whole file on every poll made
// the reads quadratic: profiled across the daemon suite, readLog was a fifth
// of the test binary's own CPU. A file's decoded records are kept with the
// offset of the last newline they ended at, for the life of the test that
// first read it, and a later read decodes only the complete lines after
// that offset. A file that is replaced (another inode) or shorter than the
// offset (truncated) is read again from its start. Callers share the decoded
// records and only read them; the slice is clipped, so a caller's append
// never writes into the shared one.
func readLog(t testing.TB, path string) []LogRecord {
	t.Helper()
	records, err := readLogRecords(t, path)
	if err != nil {
		t.Fatalf("harness: %v", err)
	}
	return records
}

// readLogRecords is readLog answering its failure instead of failing t, for a
// reader on a goroutine of its own (fault.go's record latch).
//
// A LOG'S WARNINGS ARE ITS RECORDS TOO. Every runtime writes its warn and
// error records only to the log's warnings file (agentrepl/logging
// warnings.go), so a log is read whole as the log and that file together,
// merged in timestamp order.
func readLogRecords(t testing.TB, path string) ([]LogRecord, error) {
	files := logFiles(path)
	if len(files) == 1 {
		return readFileRecords(t, path)
	}
	logRecords, err := readFileRecords(t, files[0])
	if err != nil {
		return nil, err
	}
	warningRecords, err := readFileRecords(t, files[1])
	if err != nil {
		return nil, err
	}
	// A log whose warnings file holds nothing is its own order: nothing to merge.
	if len(warningRecords) == 0 {
		return logRecords, nil
	}
	merged := append(slices.Clip(logRecords), warningRecords...)
	var parseErr error
	slices.SortStableFunc(merged, func(a, b LogRecord) int {
		at, aerr := time.Parse(time.RFC3339Nano, a.Timestamp)
		bt, berr := time.Parse(time.RFC3339Nano, b.Timestamp)
		if aerr != nil || berr != nil {
			parseErr = errors.Join(parseErr, aerr, berr)
			return 0
		}
		return at.Compare(bt)
	})
	if parseErr != nil {
		return nil, fmt.Errorf("%s: a record's timestamp does not parse: %w", path, parseErr)
	}
	return merged, nil
}

// logFiles answers the files a log at PATH is read from: the log and its
// warnings file, or PATH alone when it is itself a warnings file.
func logFiles(path string) []string {
	if isWarningsFile(path) {
		return []string{path}
	}
	return []string{path, logging.WarningsPath(path)}
}

// followLog is what a wait on the log at PATH follows: the log and its
// warnings file, and their directories.
func followLog(path string) func() []string {
	return followFiles(logFiles(path)...)
}

// isWarningsFile reports whether PATH is a log's warnings file, which a reader
// of that log already reads beside it (logFiles).
func isWarningsFile(path string) bool {
	return strings.HasSuffix(path, logging.WarningsPath(""))
}

// readFileRecords reads one log file as readLog describes.
func readFileRecords(t testing.TB, path string) ([]LogRecord, error) {
	tail := logReaderFor(t, path)
	tail.mu.Lock()
	defer tail.mu.Unlock()

	f, err := os.Open(path)
	if os.IsNotExist(err) {
		tail.reset(nil)
		return nil, nil
	}
	if err != nil {
		return nil, fmt.Errorf("read %s: %w", path, err)
	}
	defer f.Close()
	info, err := f.Stat()
	if err != nil {
		return nil, fmt.Errorf("stat %s: %w", path, err)
	}
	if tail.info == nil || !os.SameFile(tail.info, info) || info.Size() < tail.offset {
		tail.reset(info)
	}
	if info.Size() == tail.offset {
		return slices.Clip(tail.records), nil
	}
	body := make([]byte, info.Size()-tail.offset)
	if _, err := f.ReadAt(body, tail.offset); err != nil && err != io.EOF {
		return nil, fmt.Errorf("read %s: %w", path, err)
	}
	// Everything after the last newline is a record still being written.
	end := bytes.LastIndexByte(body, '\n')
	if end < 0 {
		return slices.Clip(tail.records), nil
	}
	body = body[:end+1]

	scanner := bufio.NewScanner(bytes.NewReader(body))
	scanner.Buffer(make([]byte, 0, 64*1024), 16*1024*1024)
	for scanner.Scan() {
		line := strings.TrimSpace(scanner.Text())
		if line == "" {
			continue
		}
		var rec LogRecord
		if err := json.Unmarshal([]byte(line), &rec); err != nil {
			return nil, fmt.Errorf("%s holds a non-JSONL line %q: %w", path, line, err)
		}
		rec.Raw = line
		tail.records = append(tail.records, rec)
	}
	if err := scanner.Err(); err != nil {
		return nil, fmt.Errorf("scan %s: %w", path, err)
	}
	tail.offset += int64(end + 1)
	return slices.Clip(tail.records), nil
}

// logReader is one log file's decoded records up to offset, the byte after the
// last newline they ended at.
type logReader struct {
	mu      sync.Mutex
	info    os.FileInfo
	offset  int64
	records []LogRecord
}

func (l *logReader) reset(info os.FileInfo) {
	l.info, l.offset, l.records = info, 0, nil
}

// logReaders is every log file's tail, by path, for the tests reading it.
var logReaders sync.Map

// logReaderFor answers path's tail, creating it for t: the tail is dropped when
// t ends, so a test process holds the decoded records of its live tests'
// files only. A later reader of the same path after that reads it afresh.
func logReaderFor(t testing.TB, path string) *logReader {
	if v, ok := logReaders.Load(path); ok {
		return v.(*logReader)
	}
	v, loaded := logReaders.LoadOrStore(path, &logReader{})
	if !loaded {
		t.Cleanup(func() { logReaders.CompareAndDelete(path, v) })
	}
	return v.(*logReader)
}

// Warning levels the log discipline treats as failures unless expected.
var warningLevels = map[string]bool{"warn": true, "warning": true, "error": true, "fatal": true}

// ExpectWarnings declares the operations whose WARN or ERROR records this test
// intends to produce. It WIDENS the sweep StartDaemon already armed; it does
// not arm it. Anything not declared fails the test at cleanup, which is what
// drives the daemon's warning count to zero.
func (d *Daemon) ExpectWarnings(operations ...string) {
	d.t.Helper()
	d.mu.Lock()
	for _, op := range operations {
		d.expected[op] = true
	}
	d.mu.Unlock()
}

// WorkspaceRestartWarnings are the operations a workspace restart's own
// stand-down of its shim writes at WARN or ERROR: the KillSession the fake
// shim answers by exiting, the link the exit severs, and the watches and
// redials that follow it until the replacement shim is up.
var WorkspaceRestartWarnings = []string{
	"daemon.health.open_fault",
	"daemon.rollout.relaunch",
	"daemon.sessionwatcher.link_fault",
	"daemon.sessionwatcher.reopen",
	"daemon.sessionwatcher.watch_agent",
	"daemon.sessionwatcher.watch_session",
	"daemon.shimclient.exit",
	"daemon.shimclient.kill_session",
	"daemon.shimclient.redial",
}

// ExpectWorkspaceRestartWarnings declares WorkspaceRestartWarnings with
// ExpectWarnings, for a test that restarts a workspace's shim.
func (d *Daemon) ExpectWorkspaceRestartWarnings() {
	d.t.Helper()
	d.ExpectWarnings(WorkspaceRestartWarnings...)
}

// RequireWarnings declares operations exactly as ExpectWarnings does AND
// requires each to have produced at least one WARN or ERROR record by the end
// of the test. A declaration nothing produces fails the sweep.
//
// IT IS WHAT KEEPS A DECLARATION FROM ROTTING. ExpectWarnings only widens the
// sweep, so a list written for records the daemon later stopped writing kept
// licensing them silently: the dead-shim tests still declared six
// operations whose records the death no longer writes at WARN or ERROR (one
// death, one error: 2026-10-06). An operation a test may or may not produce,
// by design, is declared with ExpectWarnings and its reason.
func (d *Daemon) RequireWarnings(operations ...string) {
	d.t.Helper()
	d.mu.Lock()
	for _, op := range operations {
		d.expected[op] = true
		d.required[op] = true
	}
	d.mu.Unlock()
}

// UnproducedRequiredWarnings answers every operation RequireWarnings declared
// that no WARN or worse record of this daemon carries, sorted.
func (d *Daemon) UnproducedRequiredWarnings() []string {
	d.mu.Lock()
	required := make([]string, 0, len(d.required))
	for op := range d.required {
		required = append(required, op)
	}
	d.mu.Unlock()
	produced := map[string]bool{}
	for _, r := range d.sweptRecords() {
		if warningLevels[strings.ToLower(r.Level)] {
			produced[r.Operation] = true
		}
	}
	var out []string
	for _, op := range required {
		if !produced[op] {
			out = append(out, op)
		}
	}
	sort.Strings(out)
	return out
}

func (d *Daemon) assertNoUnproducedRequiredWarnings() {
	if stale := d.UnproducedRequiredWarnings(); len(stale) > 0 {
		d.t.Errorf("RequireWarnings declared %d operations that produced no warning record; trim the declaration: %v", len(stale), stale)
	}
}

// countLogRecords tells a test run (testenv.LogRecordsOut) how many log
// records this Daemon's sweep answers for: everything its test's daemon or
// view wrote, read again only from where the sweep last read. Only a real
// test is counted: the owner of a shared daemon (SuiteTB) answers for no one
// test, and a stand-in (RecordingTB) names a test the run never ran.
func (d *Daemon) countLogRecords() {
	if _, real := d.t.(*testing.T); !real || os.Getenv(testenv.LogRecordsOut) == "" {
		return
	}
	if err := testenv.CountLogRecords(os.Getenv, d.t.Name(), len(d.sweptRecords())); err != nil {
		d.t.Errorf("harness: %v", err)
	}
}

// UnexpectedWarnings is the sweep's own material: every WARN or worse this
// daemon recorded whose operation no ExpectWarnings declared. The cleanup sweep
// fails the test on it; a test ABOUT the sweep reads it.
//
// It reads the run log and every per-workspace daemon sink this daemon wrote,
// narrowed to the records this Daemon answers for (view.go): a view's claimed
// workspaces, or everything no view claimed.
func (d *Daemon) UnexpectedWarnings() []LogRecord {
	records := d.sweptRecords()
	d.mu.Lock()
	defer d.mu.Unlock()
	return unexpectedWarnings(records, d.expects)
}

func (d *Daemon) assertNoUnexpectedWarnings() {
	unexpected := d.UnexpectedWarnings()
	if len(unexpected) > 0 {
		var b strings.Builder
		for _, r := range unexpected {
			b.WriteString("\n  " + r.Level + " " + r.Operation + ": " + r.Message + contextSuffix(r))
		}
		d.t.Errorf("the daemon produced %d unexpected warning records; declare them with ExpectWarnings if they are intended:%s", len(unexpected), b.String())
	}
	if d.view {
		return
	}
	if late := d.lateClaimedWarnings(); len(late) > 0 {
		d.t.Errorf("the daemon produced %d unexpected warning records for workspaces whose tests had already ended, named by the test that claimed each:\n  %s",
			len(late), strings.Join(late, "\n  "))
	}
}

// WorkspaceLogTargets are the per-workspace daemon sinks minted under THIS
// run's state root — `<state>/logs/agent-repl-<workspace>-daemon-*.log`, the
// names dlog's createTarget gives them.
//
// THE SWEEP READS THEM RATHER THAN THE WORKSPACES' OWN daemon.log, and that is
// not an optimization. `<workspace>/.claude/emacs/daemon.log` is a SYMLINK, and
// a merge takes the worktree — symlink and all — with `git worktree remove`. A
// sweep that read through the link found nothing for exactly the workspaces
// whose merge is the subject, so every warning a merged workspace logged went
// unswept. The target under the state root outlives the worktree, because the
// state root owns the daemon's durable logs.
func (d *Daemon) WorkspaceLogTargets() []string {
	d.t.Helper()
	pattern := filepath.Join(d.StateDir, "logs", "agent-repl-*-daemon-*.log")
	matches, err := filepath.Glob(pattern)
	if err != nil {
		d.t.Fatalf("harness: glob %s: %v", pattern, err)
	}
	// A target's warnings file is read with it (readLog), never twice.
	matches = slices.DeleteFunc(matches, isWarningsFile)
	sort.Strings(matches)
	return matches
}

// WorkspaceLogRecords is every record THIS daemon wrote to a per-workspace
// daemon sink.
//
// The pid filter is what keeps one state root's targets attributable: a
// restart, a successor and an incumbent share the root and each mints its own
// targets, and a successor must not be failed for the records its predecessor
// wrote (whose ExpectWarnings were declared on a different Daemon).
func (d *Daemon) WorkspaceLogRecords() []LogRecord {
	d.t.Helper()
	var out []LogRecord
	for _, target := range d.WorkspaceLogTargets() {
		for _, r := range readLog(d.t, target) {
			if r.PID == d.PID() {
				out = append(out, r)
			}
		}
	}
	return out
}

// AwaitWorkspaceLogRecordInState waits for one of this daemon's per-workspace
// records, read from the state root's targets. It is what a test whose
// workspace directory is GONE — a merged one — waits on.
func (d *Daemon) AwaitWorkspaceLogRecordInState(what string, pred func(LogRecord) bool) LogRecord {
	d.t.Helper()
	wait, cancelWait := d.waitCtx()
	defer cancelWait()
	var found LogRecord
	check := func() bool {
		for _, r := range d.WorkspaceLogRecords() {
			if pred(r) {
				found = r
				return true
			}
		}
		return false
	}
	targets := func() []string {
		return followFiles(append([]string{filepath.Join(d.StateDir, "logs", ".")}, d.WorkspaceLogTargets()...)...)()
	}
	if !awaitChange(d.t, wait, check, targets) {
		d.t.Fatalf("waiting for %s in this daemon's workspace log targets: %v", what, grantedclock.Explain(wait))
	}
	return found
}

// ShimLoggedRequest recovers the LAST request the fake shim recorded for a verb
// from its durable log sink, and reports whether one was found.
//
// It exists for the verbs that END the shim: the fake's in-memory recorder dies
// with the process, so a forced KillSession can only be asserted from something
// that outlived it.
func ShimLoggedRequest(t testing.TB, workspaceDir, rpc string, into proto.Message) bool {
	t.Helper()
	found := false
	for _, r := range readLog(t, WorkspaceLogPath(workspaceDir, "shim")) {
		if r.Operation != "shim.fake."+rpc {
			continue
		}
		encoded, ok := r.Context["request"].(string)
		if !ok {
			continue
		}
		raw, err := base64.StdEncoding.DecodeString(encoded)
		if err != nil {
			t.Fatalf("harness: the shim log's %s request is not base64: %v", rpc, err)
		}
		if err := proto.Unmarshal(raw, into); err != nil {
			t.Fatalf("harness: the shim log's %s request does not decode: %v", rpc, err)
		}
		found = true
	}
	return found
}

// AwaitShimLoggedRequestMatching waits for the LAST request the fake shim
// recorded for a verb to satisfy the predicate, leaving it decoded in `into`.
//
// It exists for the verbs a workspace sees TWICE — a session started, parked,
// and started again — where "a request was logged" is already true of the
// EARLIER one, and only the request's own content tells the two apart. Waiting
// on the durable log rather than on a live control socket is also what makes
// such a wait survive a shim whose second life the daemon may end at any
// moment.
func (d *Daemon) AwaitShimLoggedRequestMatching(workspaceDir, rpc, what string, into proto.Message, pred func() bool) {
	d.t.Helper()
	wait, cancelWait := d.waitCtx()
	defer cancelWait()
	check := func() bool { return ShimLoggedRequest(d.t, workspaceDir, rpc, into) && pred() }
	if !awaitChange(d.t, wait, check, followLog(WorkspaceLogPath(workspaceDir, "shim"))) {
		d.t.Fatalf("waiting for %s (the shim's last logged %s request): %v", what, rpc, grantedclock.Explain(wait))
	}
}

// AwaitShimLoggedRequest waits for the fake shim to have logged one request for
// a verb, and decodes the last one.
func (d *Daemon) AwaitShimLoggedRequest(workspaceDir, rpc string, into proto.Message) {
	d.t.Helper()
	wait, cancelWait := d.waitCtx()
	defer cancelWait()
	check := func() bool { return ShimLoggedRequest(d.t, workspaceDir, rpc, into) }
	if !awaitChange(d.t, wait, check, followLog(WorkspaceLogPath(workspaceDir, "shim"))) {
		d.t.Fatalf("waiting for the shim to log a %s request: %v", rpc, grantedclock.Explain(wait))
	}
}

// ClientLogPath is the sink ClientLog persists a webview's records to.
func ClientLogPath(ws *workspacev1.WorkspaceRef) string {
	return WorkspaceLogPath(ws.GetDir(), "webapp")
}

// AwaitWorkspaceLogRecord waits for a record satisfying the predicate in one
// workspace's own daemon sink. It exists for the assertions that key on a
// record's CONTEXT rather than only on its operation.
func (d *Daemon) AwaitWorkspaceLogRecord(workspaceDir, what string, pred func(LogRecord) bool) LogRecord {
	d.t.Helper()
	return d.AwaitLogRecord(WorkspaceLogPath(workspaceDir, "daemon"), what, pred)
}

// AwaitWorkspaceLogOperationCount waits until a workspace's own log sink holds
// at least `n` records under `operation` FROM THIS DAEMON.
//
// It is how a test synchronizes on a daemon-side step it cannot observe on the
// wire. The fake shim records an rpc when the request ARRIVES, so a test that
// acts the moment it sees one is racing the daemon's handling of that rpc's
// ANSWER — pushing a turn's terminal frame before the daemon has opened the
// turn, for one, which loses the terminal and hangs whatever was waiting on it.
//
// The pid scope is the same rule RunLog applies, and for the same reason: a
// workspace sink now spans daemon instances (internal/dlog/sink.go appends to
// the standing target), so an unscoped count answers "somebody did this once"
// where every caller means "THIS daemon did".
func (d *Daemon) AwaitWorkspaceLogOperationCount(workspaceDir, operation string, n int) {
	d.t.Helper()
	d.AwaitWorkspaceLogRecordCount(workspaceDir, "records under "+operation+" from this daemon", n, func(r LogRecord) bool {
		return r.Operation == operation && r.PID == d.PID()
	})
}

// AwaitWorkspaceLogRecordCount waits until a workspace's daemon log sink
// holds at least n records pred accepts, checking at every change the kernel
// reports to the sink.
func (d *Daemon) AwaitWorkspaceLogRecordCount(workspaceDir, what string, n int, pred func(LogRecord) bool) {
	d.t.Helper()
	wait, cancelWait := d.waitCtx()
	defer cancelWait()
	path := WorkspaceLogPath(workspaceDir, "daemon")
	seen := 0
	check := func() bool {
		seen = 0
		for _, r := range readLog(d.t, path) {
			if pred(r) {
				seen++
			}
		}
		return seen >= n
	}
	if !awaitChange(d.t, wait, check, followLog(path)) {
		d.t.Fatalf("waiting for %d %s in %s (saw %d): %v", n, what, path, seen, grantedclock.Explain(wait))
	}
}

// WorkspaceLogOperationCount answers how many records a workspace's log sink
// already holds under an operation FROM THIS DAEMON, for a test that needs a
// baseline. The workspace sink spans instances, so the pid scope is what makes
// "nothing spawned" an assertion about the daemon under test rather than about
// everything that ever ran against this workspace.
func (d *Daemon) WorkspaceLogOperationCount(workspaceDir, operation string) int {
	d.t.Helper()
	seen := 0
	for _, r := range readLog(d.t, WorkspaceLogPath(workspaceDir, "daemon")) {
		if r.Operation == operation && r.PID == d.PID() {
			seen++
		}
	}
	return seen
}

// WorkspaceLogTargets names every daemon-runtime target file behind one
// workspace sink, oldest first.
//
// A new daemon instance now APPENDS to the target the canonical link already
// names (internal/dlog/sink.go), so the link ordinarily spans every instance
// and this answers one file. It still answers several when the cap rolled a
// generation or an instance found nothing safe to append to, which is exactly
// when a test that spans a crash and a cold boot would otherwise read only
// part of the narrative.
func WorkspaceLogTargets(t testing.TB, workspaceDir, sink string) []string {
	t.Helper()
	link := WorkspaceLogPath(workspaceDir, sink)
	current, err := filepath.EvalSymlinks(link)
	if os.IsNotExist(err) {
		return nil
	}
	if err != nil {
		t.Fatalf("harness: resolve the %s sink link %s: %v", sink, link, err)
	}
	base := filepath.Base(current)
	marker := "-" + sink + "-"
	cut := strings.LastIndex(base, marker)
	if cut < 0 {
		t.Fatalf("harness: log target %q does not name the %q sink", current, sink)
	}
	pattern := filepath.Join(filepath.Dir(current), base[:cut+len(marker)]+"*.log")
	targets, err := filepath.Glob(pattern)
	if err != nil {
		t.Fatalf("harness: glob the %s sink targets %s: %v", sink, pattern, err)
	}
	// A target's warnings file is read with it (readLog), never twice.
	targets = slices.DeleteFunc(targets, isWarningsFile)
	mod := make(map[string]time.Time, len(targets))
	for _, target := range targets {
		info, err := os.Stat(target)
		if err != nil {
			t.Fatalf("harness: stat the %s sink target %s: %v", sink, target, err)
		}
		mod[target] = info.ModTime()
	}
	sort.SliceStable(targets, func(i, j int) bool {
		if mod[targets[i]].Equal(mod[targets[j]]) {
			return targets[i] < targets[j]
		}
		return mod[targets[i]].Before(mod[targets[j]])
	})
	return targets
}

// ReadCumulativeWorkspaceLog reads one workspace sink's records across EVERY
// daemon runtime that wrote it, oldest runtime first.
func ReadCumulativeWorkspaceLog(t testing.TB, workspaceDir, sink string) []LogRecord {
	t.Helper()
	var out []LogRecord
	for _, target := range WorkspaceLogTargets(t, workspaceDir, sink) {
		out = append(out, readLog(t, target)...)
	}
	return out
}

// CumulativeWorkspaceLogOperationCount answers how many records a workspace's
// daemon sink holds under an operation across every runtime that wrote it.
func (d *Daemon) CumulativeWorkspaceLogOperationCount(workspaceDir, operation string) int {
	d.t.Helper()
	seen := 0
	for _, r := range ReadCumulativeWorkspaceLog(d.t, workspaceDir, "daemon") {
		if r.Operation == operation {
			seen++
		}
	}
	return seen
}

// AwaitCumulativeWorkspaceLogOperationCount waits until a workspace's daemon
// sink holds at least `n` records under `operation` across every runtime that
// wrote it — the cross-restart counterpart of
// AwaitWorkspaceLogOperationCount, for a test that crashes a daemon and cold
// boots its successor.
//
// USE AwaitCumulativeWorkspaceLogMessageCount INSTEAD whenever the assertion
// that follows is about a PARTICULAR record. Most operations are written by
// several different messages, so this returns on whichever lands first and the
// assertion then reads a log its own record has not reached — a race that read
// as a real cardinality failure twice in eight runs. This one is right only
// when the count of the operation IS the subject.
func (d *Daemon) AwaitCumulativeWorkspaceLogOperationCount(workspaceDir, operation string, n int) {
	d.t.Helper()
	wait, cancelWait := d.waitCtx()
	defer cancelWait()
	seen := 0
	check := func() bool {
		seen = d.CumulativeWorkspaceLogOperationCount(workspaceDir, operation)
		return seen >= n
	}
	if !awaitChange(d.t, wait, check, d.cumulativeLogFiles(workspaceDir, "daemon")) {
		d.t.Fatalf("waiting for %d cumulative records under %s for workspace %s (saw %d): %v", n, operation, workspaceDir, seen, grantedclock.Explain(wait))
	}
}

// cumulativeLogFiles answers what a wait on a workspace sink across every
// runtime follows: the sink's link, its state-root targets and their
// directory.
func (d *Daemon) cumulativeLogFiles(workspaceDir, sink string) func() []string {
	return func() []string {
		files := append([]string{WorkspaceLogPath(workspaceDir, sink)}, WorkspaceLogTargets(d.t, workspaceDir, sink)...)
		return followFiles(files...)()
	}
}

// CumulativeWorkspaceLogMessageCount answers how many records a workspace's
// daemon sink holds under an operation whose message contains substr, across
// every runtime that wrote it.
func (d *Daemon) CumulativeWorkspaceLogMessageCount(workspaceDir, operation, substr string) int {
	d.t.Helper()
	seen := 0
	for _, r := range ReadCumulativeWorkspaceLog(d.t, workspaceDir, "daemon") {
		if r.Operation == operation && strings.Contains(r.Message, substr) {
			seen++
		}
	}
	return seen
}

// AwaitCumulativeWorkspaceLogMessageCount waits for `n` records under
// `operation` whose message contains substr.
//
// WAIT FOR THE RECORD YOU ARE ABOUT TO ASSERT ON, not for a count its
// NEIGHBOURS also satisfy. An operation is written by several distinct
// messages — `daemon.sessionwatcher.watch_session` carries "session watch
// opened", "took the session facts..." and "ignored a re-announced..." alike —
// so a wait on the operation's count returns as soon as the FIRST of them
// lands and the assertion then reads a log the record it wants has not reached.
// That is what failed TestSessionStartedReAnnouncedOnEveryNewWatch twice in
// eight in-container runs: the successor's "session watch opened" satisfied the
// count, and "took the session facts" was still on its way.
func (d *Daemon) AwaitCumulativeWorkspaceLogMessageCount(workspaceDir, operation, substr string, n int) {
	d.t.Helper()
	wait, cancelWait := d.waitCtx()
	defer cancelWait()
	seen := 0
	check := func() bool {
		seen = d.CumulativeWorkspaceLogMessageCount(workspaceDir, operation, substr)
		return seen >= n
	}
	if !awaitChange(d.t, wait, check, d.cumulativeLogFiles(workspaceDir, "daemon")) {
		d.t.Fatalf("waiting for %d cumulative %q records under %s for workspace %s (saw %d): %v", n, substr, operation, workspaceDir, seen, grantedclock.Explain(wait))
	}
}

// OpTurnOpened is the record the session watcher writes once a turn is OPEN on
// it — the point after which that turn's terminal frame will be attributed.
const OpTurnOpened = "daemon.sessionwatcher.turn_opened"

// OpTurnEnded is the operation of the prompt queue's records about a turn's
// close. One turn's close writes SEVERAL records under it (the stamp, the
// banner decision, what waits to be delivered), so a count of the operation is
// no count of turns: count TurnCloseStamped (AwaitTurnsClosed).
const OpTurnEnded = "daemon.promptqueue.turn_ended"

// TurnCloseStamped is the message of the one OpTurnEnded record each turn's
// durable close writes, after the session watcher let the turn go: nothing of
// that turn is still in flight once it is on the record.
const TurnCloseStamped = "stamped the turn's close"

// AwaitTurnsClosed waits until N turns of the workspace at WORKSPACEDIR have
// been durably closed by this daemon: N TurnCloseStamped records.
func (d *Daemon) AwaitTurnsClosed(workspaceDir string, n int) {
	d.t.Helper()
	d.AwaitWorkspaceLogRecordCount(workspaceDir, "turns durably closed by this daemon", n, func(r LogRecord) bool {
		return r.Operation == OpTurnEnded && r.Message == TurnCloseStamped && r.PID == d.PID()
	})
}

// ShimVerbOrder answers the shim.v1 verbs one workspace's fake shim received,
// in arrival order.
//
// It is the suite's ORDERING PROOF. The fake's in-memory recorder answers per
// verb, so a test asking "did Hibernate arrive before KillSession" has nothing
// to compare; the durable shim sink records every verb on one timeline, and
// this reads that timeline back.
func ShimVerbOrder(t testing.TB, workspaceDir string) []string {
	t.Helper()
	var out []string
	for _, r := range readLog(t, WorkspaceLogPath(workspaceDir, "shim")) {
		if verb, ok := strings.CutPrefix(r.Operation, "shim.fake."); ok {
			out = append(out, verb)
		}
	}
	return out
}

// AwaitShimVerbOrder waits until a workspace's shim sink holds both verbs and
// answers their order, failing if the second never arrives.
func (d *Daemon) AwaitShimVerbOrder(workspaceDir string, verbs ...string) []string {
	d.t.Helper()
	wait, cancelWait := d.waitCtx()
	defer cancelWait()
	var order []string
	check := func() bool {
		order = ShimVerbOrder(d.t, workspaceDir)
		return containsAll(order, verbs)
	}
	if !awaitChange(d.t, wait, check, followLog(WorkspaceLogPath(workspaceDir, "shim"))) {
		d.t.Fatalf("waiting for the shim to receive %v (saw %v): %v", verbs, order, grantedclock.Explain(wait))
	}
	return order
}

// containsAll reports whether every verb appears at least once in the order.
func containsAll(order []string, verbs []string) bool {
	for _, want := range verbs {
		found := false
		for _, got := range order {
			if got == want {
				found = true
				break
			}
		}
		if !found {
			return false
		}
	}
	return true
}

// contextSuffix renders a record's own structured context onto the sweep's
// failure line, keys sorted so two runs of the same fault read the same.
//
// The message alone is not enough to act on. "shim call failed" and "the
// session kill did not answer" both carry their CAUSE in the context and
// nowhere else, and a sweep failure that names neither the workspace nor the
// cause sends the next reader back to a log directory the test already
// deleted.
func contextSuffix(r LogRecord) string {
	if len(r.Context) == 0 {
		return ""
	}
	keys := make([]string, 0, len(r.Context))
	for k := range r.Context {
		keys = append(keys, k)
	}
	sort.Strings(keys)
	parts := make([]string, 0, len(keys))
	for _, k := range keys {
		parts = append(parts, fmt.Sprintf("%s=%v", k, r.Context[k]))
	}
	return " {" + strings.Join(parts, " ") + "}"
}

// unexpectedWarnings answers the records at a warning level that the test's
// declarations do not license. A predicate licensing nothing flags every one of
// them, which is what makes the sweep StartDaemon arms an assertion rather than
// a no-op.
func unexpectedWarnings(records []LogRecord, expected func(LogRecord) bool) []LogRecord {
	var out []LogRecord
	for _, r := range records {
		if warningLevels[strings.ToLower(r.Level)] && !expected(r) {
			out = append(out, r)
		}
	}
	return out
}

// holderTakes are the milliseconds each take of the shared listener from the
// socket holder took, as RECORDS tell them: the INFO record sharedTake writes
// per take (daemon.cmd.holder, took_ms), in record order. A take that failed
// its bound is an ERROR record the sweep already fails the test on, so only
// the takes that got through are measured here.
func holderTakes(records []LogRecord) []int64 {
	var out []int64
	for _, r := range records {
		if r.Operation != "daemon.cmd.holder" || r.Level != "info" {
			continue
		}
		took, ok := r.Context["took_ms"].(float64)
		if !ok {
			continue
		}
		out = append(out, int64(took))
	}
	return out
}

// reportHolderTakes prints this daemon's holder take times into the test's
// output, so the merge queue's archived gate run keeps the measurement
// sockethold.TakeBound is sized from (2026-12-14: a take ran past the bound
// under an oversubscribed host, and no passing test's take times had been
// kept to size it from again).
func (d *Daemon) reportHolderTakes() {
	if takes := holderTakes(d.sweptRecords()); len(takes) > 0 {
		d.t.Logf("harness: holder takes %v ms (bound %d ms, sized from a measured %d ms)", takes, sockethold.TakeBound.Milliseconds(), sockethold.TakeMeasured.Milliseconds())
	}
}
