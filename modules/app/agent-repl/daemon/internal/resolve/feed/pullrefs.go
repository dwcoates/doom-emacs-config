package feed

import (
	"context"
	"time"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/pullrefs"

	frontendv1 "agentrepl/proto/frontend/v1"
)

// PullReferenceStore is the durable record of the pull requests each
// workspace's text named (wsm.DB), which a bare `#<number>` resolves against
// (pullrefs.Known).
type PullReferenceStore interface {
	RecordPullReference(ctx context.Context, id ids.WorkspaceID, ref pullrefs.Ref, at time.Time) error
	PullReferences(ctx context.Context, id ids.WorkspaceID) ([]pullrefs.Ref, error)
}

const (
	// opPullReferences is the operation learning a workspace's pull requests
	// is recorded under.
	opPullReferences = "daemon.feed.pull_references"
	// opPullReferencesRestore is the operation loading them is recorded under.
	opPullReferencesRestore = "daemon.feed.pull_references_restore"
)

// SetPullTarget installs the GitHub repository a workspace's `#<number>`
// references link into, nil for none. It lives beside the workspaces' states
// rather than on one, so a reset that empties the feed keeps it.
func (r *resolver) SetPullTarget(ws ids.WorkspaceID, target *pullrefs.Target) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	r.setPullTarget(ws, target)
}

// SetPullTargetUnowned records that a workspace's references link nowhere
// for want of a GitHub owner for its account CONFIG_DIR.
func (r *resolver) SetPullTargetUnowned(ws ids.WorkspaceID, configDir string) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	r.setPullTarget(ws, nil)
	r.pullUnowned[ws] = configDir
	r.logger(ws).Debug("daemon.feed.pull_target", "the workspace's account has no GitHub owner; its pull request references link nowhere", dlog.Context{
		"config_dir": configDir,
	})
}

func (r *resolver) setPullTarget(ws ids.WorkspaceID, target *pullrefs.Target) {
	delete(r.pullUnowned, ws)
	if target == nil {
		delete(r.pullTargets, ws)
		r.logger(ws).Debug("daemon.feed.pull_target", "the workspace's pull request references link nowhere", dlog.Context{})
		return
	}
	r.pullTargets[ws] = *target
	r.logger(ws).Debug("daemon.feed.pull_target", "the workspace's pull request references link into its repository", dlog.Context{
		"owner": target.Owner, "repo": target.Repo,
	})
}

func (r *resolver) pullTarget(ws ids.WorkspaceID) *pullrefs.Target {
	target, ok := r.pullTargets[ws]
	if !ok {
		return nil
	}
	return &target
}

// knownPulls answers the pull requests workspace WS's text has named, loading
// them from the durable record the first time this process asks. They live
// beside the workspaces' states rather than on one, so a reset that empties
// the feed keeps them. A load that fails is logged at ERROR and raised on the
// topbar, and the workspace starts from none: what its text names from now on
// is still learned and recorded.
func (r *resolver) knownPulls(ws ids.WorkspaceID) *pullrefs.Known {
	if known, ok := r.pullKnown[ws]; ok {
		return known
	}
	var refs []pullrefs.Ref
	if r.deps.PullReferences != nil {
		// THE READ WAS MADE BY PRIME, off the lock (prime.go); it is timed
		// there.
		primed := r.primedFor(ws)
		loaded, err, readMs := primed.pulls, primed.pullsErr, primed.pullsRead.Milliseconds()
		switch {
		case err != nil:
			r.logger(ws).Error(opPullReferencesRestore,
				"the pull requests the workspace's text named could not be loaded; its bare references link into its own repository",
				dlog.Context{"error": err.Error(), "read_ms": readMs})
		case len(loaded) > 0:
			r.logger(ws).Info(opPullReferencesRestore, "loaded the pull requests the workspace's text named",
				dlog.Context{"pull_requests": len(loaded), "read_ms": readMs})
		default:
			r.logger(ws).Debug(opPullReferencesRestore, "the workspace's text has named no pull requests yet",
				dlog.Context{"read_ms": readMs})
		}
		refs = loaded
	}
	known := pullrefs.NewKnown(refs)
	r.pullKnown[ws] = known
	return known
}

// learnPulls adds REFS to KNOWN, workspace WS's known pull requests, and
// records each new one durably. A recording that fails is logged at ERROR and
// raised on the topbar, since a daemon restart would no longer know it; the
// workspace still knows it for as long as this process runs.
func (r *resolver) learnPulls(ws ids.WorkspaceID, known *pullrefs.Known, refs []pullrefs.Ref) {
	for _, ref := range refs {
		if !known.Learn(ref) {
			continue
		}
		fields := dlog.Context{"owner": ref.Owner, "repo": ref.Repo, "number": ref.Number}
		log := r.logger(ws)
		learned := func() { log.Debug(opPullReferences, "learned a pull request the workspace's text named", fields) }
		if r.deps.PullReferences == nil {
			learned()
			continue
		}
		// THE RECORD RUNS OFF THE LOCK (storework.go).
		at := r.deps.Now()
		r.writeAfterUnlock(func(ctx context.Context) error { return r.deps.PullReferences.RecordPullReference(ctx, ws, ref, at) },
			func(err error) {
				fields["error"] = err.Error()
				log.Error(opPullReferences,
					"a pull request the workspace's text named could not be recorded; a daemon restart will not know it", fields)
			}, learned)
	}
}

// linkPulls rewrites every drawn markdown of PARSED, workspace WS's text, with
// its references linked (pullrefs.Linkify). First every pull request the text
// names by its full address is learned (pullrefs.Refs), so a bare reference
// after it in the same text already means it; then every `<repo>#<number>`
// the linking names is learned too. The source is left as written: it is what
// a reply quotes and a search reads. Only the text's end can still grow while
// it is ARRIVING.
func (r *resolver) linkPulls(ws ids.WorkspaceID, parsed *frontendv1.ParsedProse, arriving bool) {
	known := r.knownPulls(ws)
	eachDrawnMarkdown(parsed, true, func(markdown string, ends bool) string {
		r.learnPulls(ws, known, pullrefs.Refs(markdown, arriving && ends))
		return markdown
	})
	links := pullrefs.Links{Home: r.pullTarget(ws), Known: known}
	configDir, unowned := r.pullUnowned[ws]
	eachDrawnMarkdown(parsed, true, func(markdown string, ends bool) string {
		if unowned && r.deps.Configuration != nil && pullrefs.Unhomed(markdown, links, arriving && ends) {
			// THE GAP IS MET where a reference stays plain text only for want
			// of an owner; the monitor tells the workspace once.
			r.deps.Configuration.For(ws).Unconfigured(&agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_GithubOwner{
				GithubOwner: &agentreplv1.UnconfiguredGithubOwner{ConfigDir: configDir},
			}})
		}
		linked, named := pullrefs.Linkify(markdown, links, arriving && ends)
		r.learnPulls(ws, known, named)
		return linked
	})
}
