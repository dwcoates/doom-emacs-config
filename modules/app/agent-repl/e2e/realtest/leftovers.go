//go:build realtest

package realtest

import (
	"context"
	"fmt"
	"os"
	"path/filepath"
	"sort"
	"strings"
	"time"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	"agentrepl/proto/agentrepl/v1/agentreplv1connect"
	workspacev1 "agentrepl/proto/workspace/v1"
)

// A REALTEST LEAVES THE OWNER'S STATE EXACTLY AS IT FOUND IT, and until
// 2026-09-13 it did not.
//
// Realtests 4 through 8 register, create and fork workspaces whose worktrees
// live under the RUN DIRECTORY. The worktree is removed when the run ends —
// the scratch repository is deleted, and eventually the whole run directory
// with it — but the daemon's registry row is a separate fact, and a row the
// product never forgot outlives every byte it names. The owner then sees, for
// hours afterwards, in a *Warnings* buffer of an editor nobody restarted:
//
//	workspace "workspace-c22fed997b234b27" cannot host a durable log sink
//	(registered-dir=.../scratch-repo-worktrees/workspace-c22fed997b234b27
//	[MISSING]); its records are written centrally
//
// which is the module correctly reporting a stale registry row that a realtest
// left behind. The defect is the row, not the warning.
//
// So this file is the ONE implementation of three questions, and every caller
// — the sweep's start check, its end check, `bin/realtest.sh
// --clean-leftovers`, and the act realtests' own final assertion — goes
// through it rather than spelling the same SQL and the same command file a
// second time:
//
//   - WHICH registry rows name a directory under a given prefix
//     (`LeftoverWorkspaces`);
//   - how to say so to a human (`DescribeLeftovers`);
//   - how to remove them THROUGH THE PRODUCT (`CleanLeftovers`) — finish
//     each, as abandoned, through the daemon's FinishWorkspace, never by
//     writing to the owner's database. A finished workspace's worktree is
//     removed with the finish, and the daemon purges its record three days
//     later (docs/protobuf-design/2026-12-14-finished-is-the-only-ending.md,
//     P4): finishing is the one way a workspace ends, so nothing forgets one.
//
// NOTHING HERE EVER DELETES A ROW ITSELF. The registry is the daemon's, and a
// harness that edited it directly would be repairing the evidence rather than
// exercising the product's own removal path — the one the owner would use.

// leftoverModeEnv selects what the leftover driver does when
// `bin/realtest.sh` invokes it: "report" lists and answers non-zero when any
// row exists, "clean" removes what it can first and answers non-zero only for
// what survived.
const leftoverModeEnv = "AGENT_REPL_REALTEST_LEFTOVERS"

// leftoverPrefixEnv is the directory prefix a leftover row must name to count.
// The sweep's start check passes the whole realtest root; its end check passes
// just this run's directory.
const leftoverPrefixEnv = "AGENT_REPL_REALTEST_LEFTOVER_PREFIX"

// LeftoverRemedy is the ONE line every refusal ends with, so an operator never
// has to work out what to run.
const LeftoverRemedy = "bin/realtest.sh --clean-leftovers"

// leftoverCleanCeiling bounds how long one finish may take to show up in the
// registry.
//
// The daemon answers a finish inside the call, and thirty seconds is generous past the snapshot
// this reads catching up under a slow sweep, without turning an unreachable
// daemon into a run that hangs.
//
// A var rather than a const only so leftovers_test.go can shrink it: a unit
// test of "the daemon never answered" would otherwise wait the full ceiling
// out twice, and a test that slow is a test nobody runs.
var leftoverCleanCeiling = 30 * time.Second

// leftoverPollInterval is how often the registry is re-read while waiting. Each
// read is a snapshot copy of wsm.db (state.go says why), so it is not free.
// A var for the same reason leftoverCleanCeiling is one.
var leftoverPollInterval = 250 * time.Millisecond

// LeftoverRow is one OPEN registry row naming a directory under the prefix:
// the one kind the removal path still has to finish. A finished row is the
// daemon's to purge, so it is no leftover.
type LeftoverRow struct {
	Workspace
}

// UnderDir reports whether dir lies at or beneath prefix.
//
// Compared on CLEANED paths with a separator boundary, so
// `/a/realtest-2` is not read as living under `/a/realtest`, which a plain
// string prefix would say.
//
// BOTH SIDES ARE RESOLVED THROUGH THEIR DEEPEST SURVIVING ANCESTOR, and that
// is not a nicety. The case this function exists for is a row whose directory
// is GONE while the run directory above it still stands, and on macOS the run
// directory routinely stands under a symlink (`/tmp` is `/private/tmp`,
// `/var/folders/...` is `/private/var/folders/...`). Resolving only the paths
// that still exist would canonicalize the prefix and leave the missing row
// literal, and the two spellings of one directory would then compare unequal —
// the leftover would be reported as somebody else's and left in the registry,
// which is the whole defect this file is about.
func UnderDir(dir, prefix string) bool {
	d, root := resolveThroughAncestor(dir), resolveThroughAncestor(prefix)
	if d == "" || root == "" {
		return false
	}
	if d == root {
		return true
	}
	return strings.HasPrefix(d, root+string(filepath.Separator))
}

// resolveThroughAncestor canonicalizes as much of p as still exists and puts
// the missing tail back on the end.
//
// It walks up until `EvalSymlinks` answers, which for a path that is entirely
// gone stops at a directory that is not (`/` at worst), and rejoins the
// components it climbed past. A path that exists comes back exactly as
// `EvalSymlinks` gives it, so nothing about the ordinary case changes.
func resolveThroughAncestor(p string) string {
	if p == "" {
		return ""
	}
	p = filepath.Clean(p)
	var missing []string
	current := p
	for {
		if resolved, err := filepath.EvalSymlinks(current); err == nil {
			return filepath.Join(append([]string{resolved}, missing...)...)
		}
		parent := filepath.Dir(current)
		if parent == current {
			// Nothing along the path exists, so there is nothing to resolve
			// against and the cleaned spelling is the best answer available.
			return p
		}
		missing = append([]string{filepath.Base(current)}, missing...)
		current = parent
	}
}

// LeftoverWorkspaces returns every OPEN registry row whose directory lies
// under prefix.
//
// FINISHED ROWS DO NOT COUNT. Finishing is the one way a workspace ends: it
// removes the worktree, and the daemon purges the finished record three days
// later on its own (docs/protobuf-design/2026-12-14-finished-is-the-only-
// ending.md, P3 and P4). A finished row is therefore the product's state as it
// is meant to be, not a residue a realtest left behind; an open one is.
func LeftoverWorkspaces(ctx context.Context, dbPath, prefix string) ([]LeftoverRow, error) {
	open, _, err := ReadWorkspaces(ctx, dbPath)
	if err != nil {
		return nil, fmt.Errorf("read the registry to look for rows under %s: %w", prefix, err)
	}
	var rows []LeftoverRow
	for _, ws := range open {
		if UnderDir(ws.Dir, prefix) {
			rows = append(rows, LeftoverRow{Workspace: ws})
		}
	}
	sort.Slice(rows, func(i, j int) bool { return rows[i].ID < rows[j].ID })
	return rows, nil
}

// DescribeLeftovers renders the rows the way every refusal reports them: one
// line per row, naming the id, the name, the directory, and whether that
// directory still exists. Every row is open.
//
// Whether the directory is still there is printed because it is the difference
// between a row the owner might still want (its worktree is on disk) and a row
// that can only ever produce the stale-registration warning.
func DescribeLeftovers(prefix string, rows []LeftoverRow) string {
	var b strings.Builder
	fmt.Fprintf(&b, "%d open workspace row(s) in the registry name a directory under %s:\n", len(rows), prefix)
	for _, row := range rows {
		state := "open"
		onDisk := "MISSING"
		if info, err := os.Stat(row.Dir); err == nil && info.IsDir() {
			onDisk = "on disk"
		}
		fmt.Fprintf(&b, "  %s  %s  (%s, %s)  %s\n", row.ID, orUnknown(row.Name), state, onDisk, row.Dir)
	}
	return b.String()
}

// LeftoverVerbs are the daemon verbs a clean asks for.
type LeftoverVerbs interface {
	// Finish finishes the workspace as abandoned, as the user, without
	// standing: its session stops and its worktree is removed.
	Finish(ctx context.Context, id string) error
}

// DaemonVerbs is the LeftoverVerbs of the daemon serving STATEDIR: its own
// FinishWorkspace rpc, over the address its daemon.addr advertises. It is the
// same door the editor's finish takes.
func DaemonVerbs(stateDir string) LeftoverVerbs { return daemonVerbs{stateDir: stateDir} }

type daemonVerbs struct{ stateDir string }

func (d daemonVerbs) client() (agentreplv1connect.AgentReplClient, error) {
	addr, err := DaemonStopAddress(d.stateDir)
	if err != nil {
		return nil, err
	}
	return daemonStopClient(addr), nil
}

func (d daemonVerbs) Finish(ctx context.Context, id string) error {
	client, err := d.client()
	if err != nil {
		return err
	}
	resp, err := client.FinishWorkspace(ctx, connect.NewRequest(&agentreplv1.FinishWorkspaceRequest{
		Workspace: &workspacev1.WorkspaceRef{Id: id},
		Requester: &agentreplv1.WorkspaceRequester{Asker: &agentreplv1.WorkspaceRequester_User{User: &agentreplv1.WorkspaceRequesterUser{}}},
		Outcome:   &agentreplv1.FinishWorkspaceRequest_Abandoned{Abandoned: &agentreplv1.FinishWorkspaceAbandoned{}},
	}))
	if err != nil {
		return fmt.Errorf("FinishWorkspace %s: %w", id, err)
	}
	if refused := resp.Msg.GetError(); refused != nil {
		return fmt.Errorf("the daemon refused to finish %s: %v", id, refused)
	}
	return nil
}

// CleanLeftovers finishes every open row under prefix THROUGH THE DAEMON, as
// abandoned, and answers what is still open.
//
// It reports progress through `log` rather than through a testing.T, because
// its callers are a test, a sweep-end hook and an operator command, and only
// one of those has a T. An error answer is reserved for "the registry could
// not be read at all"; a row the daemon declined to finish is not an error but
// a SURVIVOR, returned so the caller can fail on it with the evidence in hand.
func CleanLeftovers(ctx context.Context, dbPath string, verbs LeftoverVerbs, prefix string, log func(string)) ([]LeftoverRow, error) {
	if log == nil {
		log = func(string) {}
	}
	rows, err := LeftoverWorkspaces(ctx, dbPath, prefix)
	if err != nil {
		return nil, err
	}
	if len(rows) == 0 {
		return nil, nil
	}
	log(fmt.Sprintf("finishing %d leftover open workspace row(s) under %s through the daemon", len(rows), prefix))

	for _, row := range rows {
		if err := verbs.Finish(ctx, row.ID); err != nil {
			log(fmt.Sprintf("could not have the daemon finish %s (%s): %v", row.ID, row.Name, err))
			continue
		}
		log(fmt.Sprintf("the daemon finished %s (%s)", row.ID, row.Name))
		if !pollUntil(ctx, leftoverCleanCeiling, leftoverPollInterval, func() bool {
			return leftoverRowIsFinished(ctx, dbPath, row.ID)
		}) {
			log(fmt.Sprintf("%s (%s) did not read back finished within %s", row.ID, row.Name, leftoverCleanCeiling))
		}
	}

	remaining, err := LeftoverWorkspaces(ctx, dbPath, prefix)
	if err != nil {
		return nil, err
	}
	return remaining, nil
}

// leftoverRowIsFinished answers whether the registry now holds id as finished,
// or no longer holds it at all. A read that fails answers false rather than
// propagating: the caller is polling, and a transient snapshot failure is a
// reason to look again, not a verdict.
func leftoverRowIsFinished(ctx context.Context, dbPath, id string) bool {
	open, _, err := ReadWorkspaces(ctx, dbPath)
	if err != nil {
		return false
	}
	for _, ws := range open {
		if ws.ID == id {
			return false
		}
	}
	return true
}

// pollUntil re-reads a predicate until it holds or the ceiling expires, and
// answers whether it held. It exists because this file's callers include a
// plain command with no testing.T to hand to `waitUntil`.
func pollUntil(ctx context.Context, ceiling, interval time.Duration, predicate func() bool) bool {
	deadline := time.Now().Add(ceiling)
	for {
		if predicate() {
			return true
		}
		if time.Now().After(deadline) {
			return false
		}
		select {
		case <-ctx.Done():
			return false
		case <-time.After(interval):
		}
	}
}
