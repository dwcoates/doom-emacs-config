// Package configmonitor is the Configuration Monitor: it tells a workspace,
// once per feature, that something the workspace did met a feature of
// agent-repl the user has not configured (agentrepl.v1.UnconfiguredFeature).
//
// WHO REPORTS. Every daemon site that meets an unconfigured feature while
// serving a workspace reports it through the Gaps it is handed (For), and
// every other system reports through agentrepl.v1.ReportUnconfiguredFeature.
// The site keeps surfacing its own outcome as before (an error, a link that
// went to the browser); the report is in addition, never instead.
//
// WHAT THE WORKSPACE SEES. One prompt the daemon sends, of origin
// PROMPT_ORIGIN_CONFIGURATION_NOTICE, composed from the
// configuration-notice brief: the feed draws it as a red-bordered bubble
// headed "Zettel Configuration Monitor", and the agent reads it as a request
// to tell the user and to offer /agent-repl-install if the user agrees.
//
// ONCE PER WORKSPACE PER FEATURE. The notice is claimed durably before it is
// submitted (wsm configuration_notices), so a workspace is told of a feature
// once across every daemon restart; a submission that fails releases its
// claim. A repeat report within one daemon's life never reaches the store.
//
// NOTHING THAT REPORTS EVER WAITS ON A DELIVERY: Report only appends, and one
// loop (Run) delivers, as every notifier of an agent does (noticeloop).
package configmonitor

import (
	"context"
	"errors"
	"fmt"
	"sync"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/briefprompt"
	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/merge"
	"agent-repld/internal/noticeloop"
	"agent-repld/internal/prompthandler"
	"agent-repld/internal/unconfigured"
	"agent-repld/internal/usersetup"
	"agent-repld/internal/wsm"
)

// op is the operation every record of this package carries.
const op = "daemon.configmonitor"

// Brief is the brief a notice is composed from.
const Brief = "configuration-notice"

// Origin is the notice's prompt origin.
const Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_CONFIGURATION_NOTICE

// Store is the durable record of the notices each workspace was told
// (wsm.DB).
type Store interface {
	Workspace(ctx context.Context, id wsm.WorkspaceID) (wsm.Workspace, error)
	ClaimConfigurationNotice(ctx context.Context, id wsm.WorkspaceID, feature string) (bool, error)
	ReleaseConfigurationNotice(ctx context.Context, id wsm.WorkspaceID, feature string) error
}

// Deps are the monitor's collaborators: everything but the prompt handler,
// which is handed to Run.
type Deps struct {
	Store Store
	// Briefs loads and splices a brief at use time.
	Briefs merge.BriefLoader
	// Notices measures every notice submitted (briefprompt.Composer.Meter).
	Notices briefprompt.Meter
	// MintKey mints an idempotency key for one submission.
	MintKey func(prefix string) (string, error)
	Log     dlog.Surfaces
}

// meeting is one report: a workspace met a feature.
type meeting struct {
	ws          ids.WorkspaceID
	feature     *agentreplv1.UnconfiguredFeature
	description Description
}

// fields is the context every record about M carries.
func (m meeting) fields() dlog.Context {
	return dlog.Context{"workspace": string(m.ws), dlog.KeyWorkspaceID: string(m.ws), "feature": m.description.Key, "missing": m.description.Missing}
}

// Monitor is the Configuration Monitor.
type Monitor struct {
	deps Deps
	loop *noticeloop.Loop[meeting]

	mu sync.Mutex
	// reported is every (workspace, feature) reported in this daemon's life
	// whose notice was not given up on, so a repeat skips the store.
	reported map[reportKey]struct{}
}

// reportKey is one workspace's one feature.
type reportKey struct {
	ws      ids.WorkspaceID
	feature string
}

// New builds the monitor.
func New(deps Deps) *Monitor {
	m := &Monitor{deps: deps, reported: map[reportKey]struct{}{}}
	m.loop = noticeloop.New(func(mt meeting) {
		deps.Log.Global().Info(op, "an unconfigured feature was met after the monitor stopped, as the daemon stood down; the workspace is not told", mt.fields())
	})
	return m
}

// Validate answers the description of FEATURE, or why it names no feature
// this daemon knows (Describe): the check a reporter from outside the daemon
// is held to before Report.
func Validate(feature *agentreplv1.UnconfiguredFeature) (Description, error) {
	return Describe(feature)
}

// Report records that workspace WS met FEATURE, and never blocks. A feature
// Describe refuses is a defect in the reporting site, which builds the
// feature itself: it panics. A reporter from outside the daemon is checked
// with Validate first.
func (m *Monitor) Report(ws ids.WorkspaceID, feature *agentreplv1.UnconfiguredFeature) {
	description, err := Describe(feature)
	if err != nil {
		panic(fmt.Sprintf("configmonitor: a site reported an unconfigured feature it did not build whole: %v", err))
	}
	key := reportKey{ws: ws, feature: description.Key}
	m.mu.Lock()
	_, repeat := m.reported[key]
	m.reported[key] = struct{}{}
	m.mu.Unlock()
	mt := meeting{ws: ws, feature: feature, description: description}
	if repeat {
		m.deps.Log.Global().Debug(op, "the workspace met an unconfigured feature it was already reported for; nothing more is sent", mt.fields())
		return
	}
	m.loop.Report(mt)
}

// forget drops KEY from the reported set, so a later meeting is delivered.
func (m *Monitor) forget(key reportKey) {
	m.mu.Lock()
	delete(m.reported, key)
	m.mu.Unlock()
}

var _ unconfigured.Monitor = (*Monitor)(nil)

// For answers the Gaps a site serving workspace WS reports through.
func (m *Monitor) For(ws ids.WorkspaceID) unconfigured.Gaps {
	return gaps{m: m, ws: ws}
}

// gaps is For's answer.
type gaps struct {
	m  *Monitor
	ws ids.WorkspaceID
}

// Unconfigured implements unconfigured.Gaps.
func (g gaps) Unconfigured(feature *agentreplv1.UnconfiguredFeature) { g.m.Report(g.ws, feature) }

// Run delivers every reported meeting until ctx ends, then every one still
// pending.
func (m *Monitor) Run(ctx context.Context, prompts prompthandler.Submitter) {
	m.loop.Run(ctx, func(ctx context.Context, mt meeting) { m.deliver(ctx, prompts, mt) })
}

// Values are the brief's placeholders for D.
func Values(d Description) map[string]string {
	return map[string]string{
		"feature": d.Name,
		"missing": d.Missing,
		"effect":  d.Effect,
		"setup":   "the " + d.SetupRow + " row of " + usersetup.Doc,
	}
}

// deliver tells MT's workspace, unless it is closed or was told already.
func (m *Monitor) deliver(ctx context.Context, prompts prompthandler.Submitter, mt meeting) {
	log := m.deps.Log.Global()
	fields := mt.fields()
	key := reportKey{ws: mt.ws, feature: mt.description.Key}
	record, err := m.deps.Store.Workspace(ctx, mt.ws)
	switch {
	case errors.Is(err, wsm.ErrNotFound):
		log.Info(op, "the workspace that met an unconfigured feature is gone; it is not told", fields)
		return
	case err != nil:
		m.forget(key)
		log.Error(op, "could not read the workspace that met an unconfigured feature; it is not told", dlog.WithCause(fields, err))
		return
	case record.Finished:
		m.forget(key)
		log.Info(op, "the workspace that met an unconfigured feature is closed; it runs no session to tell", fields)
		return
	}
	claimed, err := m.deps.Store.ClaimConfigurationNotice(ctx, mt.ws, mt.description.Key)
	if err != nil {
		m.forget(key)
		log.Error(op, "could not claim the workspace's configuration notice; it is not told", dlog.WithCause(fields, err))
		return
	}
	if !claimed {
		log.Debug(op, "the workspace was told of this unconfigured feature already; it is not told again", fields)
		return
	}
	turn, err := briefprompt.Composer{Briefs: m.deps.Briefs, MintKey: m.deps.MintKey, Meter: m.deps.Notices}.
		Submit(ctx, prompts, mt.ws, Brief, Values(mt.description), "configuration-notice", Origin)
	if err != nil {
		m.forget(key)
		if rerr := m.deps.Store.ReleaseConfigurationNotice(ctx, mt.ws, mt.description.Key); rerr != nil {
			log.Error(op, "could not release the claim of a configuration notice that was never submitted; the workspace is not told of this feature again", dlog.WithCause(fields, rerr))
		}
		log.Error(op, "could not submit the configuration notice; the workspace is not told", dlog.WithCause(dlog.Merge(fields, dlog.Context{"step": stepWord(briefprompt.StepOf(err))}), err))
		return
	}
	fields["turn"] = string(turn)
	log.Info(op, "told the workspace it met an unconfigured feature", fields)
}

// stepWord names a failed submission's step for the record.
func stepWord(step briefprompt.Step) string {
	switch step {
	case briefprompt.StepCompose:
		return "compose"
	case briefprompt.StepMint:
		return "mint"
	case briefprompt.StepSubmit:
		return "submit"
	default:
		panic(fmt.Sprintf("configmonitor: a submission failed at no step briefprompt names (%d)", step))
	}
}
