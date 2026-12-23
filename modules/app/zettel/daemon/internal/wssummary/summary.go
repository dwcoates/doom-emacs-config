// Package wssummary keeps the workspace summary the topbar draws: the long
// summary of two to four sentences and the one imperative sentence distilled
// from it that a workspace's own agent sets to state its task
// (zettel.v1.SetWorkspaceSummary). It keeps the workspace's ACTIVITY too:
// the summary at turn resolution, the one short sentence the agent sets to
// say what its last turn did (zettel.v1.SetWorkspaceActivity), which the
// settled footer draws and its status reads answer (activity.go). Both are dropped at a
// /clear.
//
// THE AGENT OWNS THE SUMMARY; THE DAEMON DISTILLS NOTHING. The keeper stores
// what the agent set, installs it in the topbar, draws it again at every
// registration so a restarted daemon shows it at once, and drops it at a
// /clear, which ends the conversation it described.
//
// NO WHOLE SUMMARY IS A SUMMARY OWED. While none stands — a new workspace, one
// whose /clear dropped it, or one whose agent set a short summary before long
// summaries existed — every user's or agent's prompt to the workspace is
// closed by the BriefOwed note asking the agent to set one (OwedNote). The
// stored row, read whole (wsm.WorkspaceSummary.Complete), IS the owed state,
// so the two can never disagree.
package wssummary

import (
	"context"
	"fmt"
	"strings"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/prompts"
	"zettel/daemon/internal/textline"
	"zettel/daemon/internal/wsm"
)

// BriefOwed is the note a prompt to a workspace with no summary closes with.
const BriefOwed = "workspace-summary-owed"

// The bounds of a short summary, in words.
const (
	MinWords = 2
	MaxWords = 15
)

// The bounds of a long summary: sentences, and words in all.
const (
	LongMinSentences = 2
	LongMaxSentences = 4
	LongMaxWords     = 80
)

// The keeper's operations, one per logical branch.
const (
	opRestore = "daemon.wssummary.restore"
	opSet     = "daemon.wssummary.set"
	opReset   = "daemon.wssummary.context_reset"
	opOwed    = "daemon.wssummary.owed"
	opTitle   = "daemon.wssummary.vendor_title"
	// opActivity is SetActivity's operation, opRestoreActivity Restore's
	// branch for the activity, and opResetActivity OnContextReset's.
	opActivity        = "daemon.wssummary.set_activity"
	opRestoreActivity = "daemon.wssummary.restore_activity"
	opResetActivity   = "daemon.wssummary.context_reset_activity"
)

// clauseMarks are the marks a summary never carries: each joins what would
// otherwise be several clauses, and a summary is one plain sentence.
var clauseMarks = []string{",", ";", ":", "(", ")", "—", "–", " - "}

// ValidateShort answers why SHORT is not a short summary the title line
// draws: not one line holding one sentence of MinWords to MaxWords words
// (textline.OneSentence), or carrying a clause-joining mark. Nil for one the
// title line draws.
func ValidateShort(short string) error {
	if err := textline.OneSentence("short summary", short, MinWords, MaxWords); err != nil {
		return err
	}
	for _, mark := range clauseMarks {
		if strings.Contains(short, mark) {
			return fmt.Errorf("a short summary is one plain sentence, so it carries no %q joining clauses", strings.TrimSpace(mark))
		}
	}
	return nil
}

// ValidateLong answers why LONG is not a long summary the title's hover
// popup shows: not one paragraph of LongMinSentences to LongMaxSentences
// sentences and at most LongMaxWords words (textline.Paragraph). Nil for one
// the popup shows.
func ValidateLong(long string) error {
	return textline.Paragraph("long summary", long, LongMinSentences, LongMaxSentences, LongMaxWords)
}

// Store keeps each workspace's summary (wsm).
type Store interface {
	// PutWorkspaceSummary records the summary, both parts, replacing any it
	// had.
	PutWorkspaceSummary(ctx context.Context, ws ids.WorkspaceID, summary wsm.WorkspaceSummary) error
	// DropWorkspaceSummary deletes the summary, reporting whether one stood.
	DropWorkspaceSummary(ctx context.Context, ws ids.WorkspaceID) (bool, error)
	// WorkspaceSummaryOf loads the summary; the bool is false when none
	// stands.
	WorkspaceSummaryOf(ctx context.Context, ws ids.WorkspaceID) (wsm.WorkspaceSummary, bool, error)
	// PutVendorTitle records the vendor's title for the conversation,
	// replacing any it had.
	PutVendorTitle(ctx context.Context, ws ids.WorkspaceID, title string) error
	// DropVendorTitle deletes the vendor's title, reporting whether one
	// stood.
	DropVendorTitle(ctx context.Context, ws ids.WorkspaceID) (bool, error)
	// PutWorkspaceActivity records the activity, replacing any it had.
	PutWorkspaceActivity(ctx context.Context, ws ids.WorkspaceID, activity string) error
	// DropWorkspaceActivity deletes the activity, reporting whether one
	// stood.
	DropWorkspaceActivity(ctx context.Context, ws ids.WorkspaceID) (bool, error)
	// WorkspaceActivityOf loads the activity; the bool is false when none
	// stands.
	WorkspaceActivityOf(ctx context.Context, ws ids.WorkspaceID) (string, bool, error)
}

// Footer draws the activity while nothing is in flight.
type Footer interface {
	// SetWorkspaceActivity installs the activity; the empty one retracts it.
	SetWorkspaceActivity(ws ids.WorkspaceID, activity string)
}

// Topbar installs the summary the title line draws.
type Topbar interface {
	// SetSummary installs the summary; the zero summary retracts it.
	SetSummary(ws ids.WorkspaceID, summary wsm.WorkspaceSummary)
}

// Deps are the keeper's collaborators.
type Deps struct {
	// Store keeps the summaries.
	Store Store
	// Topbar draws them.
	Topbar Topbar
	// Footer draws the activities.
	Footer Footer
	// PromptsDir is where BriefOwed is read from AT USE TIME, so an edit
	// takes effect without a daemon bounce.
	PromptsDir string
	// Log is the keeper's canonical logger.
	Log dlog.Logger
}

// Keeper keeps every workspace's summary.
type Keeper struct {
	deps Deps
}

// New builds a keeper. It panics on a missing collaborator, because a
// half-wired keeper is a boot defect, not a runtime condition.
func New(deps Deps) *Keeper {
	if deps.Store == nil || deps.Topbar == nil || deps.Footer == nil || deps.Log == nil || deps.PromptsDir == "" {
		panic("wssummary: New requires Store, Topbar, Footer, PromptsDir and Log")
	}
	return &Keeper{deps: deps}
}

// Restore installs the workspace's stored activity into the footer and its
// stored summary into the topbar. The daemon
// calls it at the workspace's registration, so a restart draws it at once, however long
// the session stays down. A summary with no long summary is installed too:
// its short summary is still the title, and the workspace owes the whole
// summary at its next prompt. A failed read is recorded and returned.
func (k *Keeper) Restore(ctx context.Context, ws ids.WorkspaceID) error {
	if err := k.restoreActivity(ctx, ws); err != nil {
		return err
	}
	fields := dlog.Context{"workspace": string(ws)}
	summary, found, err := k.deps.Store.WorkspaceSummaryOf(ctx, ws)
	if err != nil {
		k.deps.Log.Error(opRestore, "the stored workspace summary could not be read", dlog.WithCause(fields, err))
		return fmt.Errorf("read the summary of %q: %w", ws, err)
	}
	if !found {
		k.deps.Log.Debug(opRestore, "the workspace has no summary to restore; it owes one", fields)
		return nil
	}
	k.deps.Topbar.SetSummary(ws, summary)
	fields["complete"] = summary.Complete()
	k.deps.Log.Debug(opRestore, "restored the workspace summary", fields)
	return nil
}

// Set records SUMMARY as the workspace's and installs it in the topbar. The
// summary's format is the caller's to have validated (ValidateLong,
// ValidateShort); a write that fails is recorded and returned, with the
// topbar left on the summary it had.
func (k *Keeper) Set(ctx context.Context, ws ids.WorkspaceID, summary wsm.WorkspaceSummary) error {
	fields := dlog.Context{"workspace": string(ws), "short_summary": summary.Short, "long_summary": summary.Long}
	if err := k.deps.Store.PutWorkspaceSummary(ctx, ws, summary); err != nil {
		k.deps.Log.Error(opSet, "the workspace summary could not be recorded", dlog.WithCause(fields, err))
		return fmt.Errorf("record the summary of %q: %w", ws, err)
	}
	k.deps.Topbar.SetSummary(ws, summary)
	k.deps.Log.Info(opSet, "the workspace set its summary", fields)
	return nil
}

// OnContextReset drops the workspace's summary at a /clear, which ends the
// conversation it described, and retracts it from the topbar: the workspace
// owes a new one, which its next prompt asks for. It drops the activity
// likewise (resetActivity). A drop that fails is recorded and leaves what it
// would have dropped standing.
func (k *Keeper) OnContextReset(ws ids.WorkspaceID) {
	k.resetActivity(ws)
	fields := dlog.Context{"workspace": string(ws)}
	dropped, err := k.deps.Store.DropWorkspaceSummary(context.Background(), ws)
	if err != nil {
		k.deps.Log.Error(opReset, "the summary a /clear ended could not be dropped; it stands until the workspace sets another", dlog.WithCause(fields, err))
		return
	}
	k.deps.Topbar.SetSummary(ws, wsm.WorkspaceSummary{})
	fields["dropped"] = dropped
	k.deps.Log.Info(opReset, "a /clear ended the summarized conversation; the workspace owes a new summary", fields)
}

// OnVendorTitle records the vendor's own title for the workspace's
// conversation (its ai-title), which the topbar draws while no summary
// stands, so `workspace find` still has words for a workspace closed before
// its agent set a summary. An empty TITLE is the vendor retracting it, and
// drops the stored one. It is no summary: the workspace still owes one. A
// write that fails is recorded and leaves the stored title as it was.
func (k *Keeper) OnVendorTitle(ws ids.WorkspaceID, title string) {
	fields := dlog.Context{"workspace": string(ws), "title": title}
	if title == "" {
		dropped, err := k.deps.Store.DropVendorTitle(context.Background(), ws)
		if err != nil {
			k.deps.Log.Error(opTitle, "the vendor's retracted title could not be dropped; it stands", dlog.WithCause(fields, err))
			return
		}
		fields["dropped"] = dropped
		k.deps.Log.Debug(opTitle, "the vendor retracted its title; the stored one is dropped", fields)
		return
	}
	if err := k.deps.Store.PutVendorTitle(context.Background(), ws, title); err != nil {
		k.deps.Log.Error(opTitle, "the vendor's title could not be recorded", dlog.WithCause(fields, err))
		return
	}
	k.deps.Log.Debug(opTitle, "recorded the vendor's title for the conversation", fields)
}

// OwedNote answers the meta-wrapped BriefOwed note a prompt to the workspace
// closes with while it has no whole summary standing, and false when one
// stands. A read or a brief that fails is recorded and returned, so a prompt
// is never sent without the note it owes.
func (k *Keeper) OwedNote(ctx context.Context, ws ids.WorkspaceID) (string, bool, error) {
	fields := dlog.Context{"workspace": string(ws), "brief": BriefOwed}
	summary, found, err := k.deps.Store.WorkspaceSummaryOf(ctx, ws)
	if err != nil {
		k.deps.Log.Error(opOwed, "could not read whether the workspace owes a summary", dlog.WithCause(fields, err))
		return "", false, fmt.Errorf("read the summary of %q: %w", ws, err)
	}
	if found && summary.Complete() {
		return "", false, nil
	}
	fields["short_only"] = found
	note, err := Note(k.deps.PromptsDir)
	if err != nil {
		k.deps.Log.Error(opOwed, "could not compose the note asking for a summary", dlog.WithCause(fields, err))
		return "", false, err
	}
	k.deps.Log.Debug(opOwed, "the workspace owes a summary; the prompt asks for one", fields)
	return note, true, nil
}

// Note composes the meta-wrapped note asking for a summary from the
// BriefOwed brief in PROMPTSDIR, exactly as OwedNote appends it.
func Note(promptsDir string) (string, error) {
	brief, err := prompts.Load(promptsDir, BriefOwed)
	if err != nil {
		return "", fmt.Errorf("read the %s brief: %w", BriefOwed, err)
	}
	note, err := brief.Splice(nil)
	if err != nil {
		return "", fmt.Errorf("splice the %s brief: %w", BriefOwed, err)
	}
	return prompts.Wrap("\n\n" + note), nil
}
