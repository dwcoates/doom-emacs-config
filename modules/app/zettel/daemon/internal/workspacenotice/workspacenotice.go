// Package workspacenotice tells workspaces about the workspaces DERIVED from
// them (zettel.v1.CreateWorkspaceRequest): the workspace whose branch a new
// workspace was cut from, and the workspace whose conversation it forked.
//
// WHO IS TOLD WHAT. A derived workspace has up to two sources -- its owner
// (wsm.Workspace.Parent, the branch it was cut from and lands into) and its
// context source (wsm.Workspace.ContextFrom) -- and each source is told,
// briefly, when the derived workspace is created, when it lands, and when it
// closes without landing. A workspace that is both sources gets ONE notice.
// The requester (wsm.Workspace.RequestedBy) is never told about its own act,
// and a closed source is not told: it runs no session to tell.
//
// A PARENT THAT DOES NOT FOLLOW ITS CHILD IS NEVER TOLD HERE, in any role
// (wsm.Workspace.ParentFollows): a workspace the user made or moved under it,
// or an agent filed under it, is quiet to it (owner ruling, 2026-12-04). The
// same fact decides the family notices: only a followed child is told to its
// followed siblings, and told of them.
//
// THE NOTICE TAKES THE PATH EVERY UNDER-THE-HOOD REPORT TO AN AGENT TAKES: a
// prompt submitted through the prompt handler, delivered on arrival: it joins a
// running turn after its current tool call and wakes an idle agent. The brief notices ride
// PROMPT_ORIGIN_DERIVED_WORKSPACE_NOTICE, which the feed draws no row for.
//
// NOTHING THAT REPORTS EVER WAITS ON A DELIVERY. Report only appends; one loop
// (Run) delivers, and it delivers everything pending before it ends, so no
// event reported before the daemon's exit is lost to it.
package workspacenotice

import (
	"context"
	"fmt"
	"strings"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/briefprompt"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/merge"
	"zettel/daemon/internal/noticeloop"
	"zettel/daemon/internal/prompthandler"
	"zettel/daemon/internal/wsm"
)

// op is the operation every record of this package carries.
const op = "daemon.workspacenotice"

// The briefs a notice is composed from.
const (
	// BriefDerived is the brief a source is told a derived workspace's event
	// by. Its first line is the notice's headline.
	BriefDerived = "derived-workspace-notice"
	// BriefSibling is the brief an open child is told a new sibling by.
	BriefSibling = "workspace-sibling-notice"
	// BriefChild is the brief a new child is told its parent and siblings by.
	BriefChild = "workspace-child-notice"
)

// The notices' prompt origins.
const (
	OriginDerived = conversationv1.PromptOrigin_PROMPT_ORIGIN_DERIVED_WORKSPACE_NOTICE
)

// Kind is what happened to a derived workspace.
type Kind int

const (
	// Created: the derived workspace was created.
	Created Kind = iota
	// Landed: the derived workspace's branch landed in its target.
	Landed
	// FinishedWithoutLanding: the derived workspace finished and never landed.
	FinishedWithoutLanding
	// Adopted: an existing workspace became a child of a parent (retarget).
	// Only its new siblings are told; the workspace itself is told by the
	// retarget notice.
	Adopted
)

// String is the kind's name in records.
func (k Kind) String() string {
	switch k {
	case Created:
		return "created"
	case Landed:
		return "landed"
	case FinishedWithoutLanding:
		return "finished_without_landing"
	case Adopted:
		return "adopted"
	}
	panic("workspacenotice: undeclared event kind")
}

// Event is one thing that happened to a derived workspace.
type Event struct {
	Kind Kind
	// Workspace is the derived workspace as it stood when the event happened.
	Workspace wsm.Workspace
	// unread marks an event whose Workspace carries only its ID (a landing,
	// told by id): the delivery reads the rest from the registry.
	unread bool
}

// Workspaces reads the registry.
type Workspaces interface {
	Workspace(ctx context.Context, id wsm.WorkspaceID) (wsm.Workspace, error)
	ListWorkspaces(ctx context.Context) ([]wsm.Workspace, error)
}

// Deps are the service's collaborators: everything but the prompt handler,
// which is handed to Run.
type Deps struct {
	Workspaces Workspaces
	// Briefs loads and splices a brief at use time.
	Briefs merge.BriefLoader
	// Notices measures every notice this service submits
	// (briefprompt.Composer.Meter). REQUIRED.
	Notices briefprompt.Meter
	// FamilyNotices is whether a child's siblings, and the child itself, are
	// told of its family (tellFamily). Off, each notice it would have sent is
	// counted as suppressed and nothing is submitted: a family notice starts
	// a turn in every sibling, reviving parked ones (owner ruling,
	// 2026-11-15, ZETTEL_SIBLING_NOTICES).
	FamilyNotices bool
	// MintKey mints an idempotency key for one submission.
	MintKey func(prefix string) (string, error)
	Log     dlog.Surfaces
}

// Service is the notifier.
type Service struct {
	deps Deps
	loop *noticeloop.Loop[Event]
}

// New builds the service.
func New(deps Deps) *Service {
	s := &Service{deps: deps}
	s.loop = noticeloop.New(func(event Event) {
		deps.Log.Global().Info(op, "a derived workspace's event came after the notifier stopped, as the daemon stood down; its sources are not told", eventFields(event))
	})
	return s
}

// Report appends EVENT for the loop and never blocks.
func (s *Service) Report(event Event) { s.loop.Report(event) }

// ReportCreated implements workspace.DerivedReporter: WS was just created.
func (s *Service) ReportCreated(ws wsm.Workspace) {
	s.Report(Event{Kind: Created, Workspace: ws})
}

// ReportAdopted tells WS's new siblings that WS became their sibling: it was
// retargeted under a parent. The workspace itself is told by the retarget
// notice, which carries its sibling list.
func (s *Service) ReportAdopted(ws ids.WorkspaceID) {
	s.Report(Event{Kind: Adopted, Workspace: wsm.Workspace{ID: ws}, unread: true})
}

// SiblingNames names WS's open siblings, for a notice that lists them.
func (s *Service) SiblingNames(ctx context.Context, ws ids.WorkspaceID) ([]string, error) {
	record, err := s.deps.Workspaces.Workspace(ctx, ws)
	if err != nil {
		return nil, fmt.Errorf("read %s: %w", ws, err)
	}
	all, err := s.deps.Workspaces.ListWorkspaces(ctx)
	if err != nil {
		return nil, fmt.Errorf("list siblings of %s: %w", ws, err)
	}
	return siblingNames(all, record), nil
}

func siblingNames(all []wsm.Workspace, ws wsm.Workspace) []string {
	return quotedNames(wsm.Siblings(all, ws))
}

// quotedNames names each of WORKSPACES as inline code.
func quotedNames(workspaces []wsm.Workspace) []string {
	var names []string
	for _, ws := range workspaces {
		names = append(names, "`"+ws.Name+"`")
	}
	return names
}

// followedSiblings are WS's open siblings its parent follows
// (wsm.Workspace.ParentFollows), the family a followed child is told of: a
// sibling the parent does not follow is quiet, as it is to the parent.
func followedSiblings(all []wsm.Workspace, ws wsm.Workspace) []wsm.Workspace {
	var out []wsm.Workspace
	for _, sib := range wsm.Siblings(all, ws) {
		if sib.ParentFollows {
			out = append(out, sib)
		}
	}
	return out
}

// TurnStarted implements wsedges.Observer: a turn is no derived event.
func (s *Service) TurnStarted(ids.WorkspaceID) {}

// TurnEnded implements wsedges.Observer: a turn is no derived event.
func (s *Service) TurnEnded(ids.WorkspaceID) {}

// TurnEndedUnobserved implements wsedges.Observer: an end no daemon watched
// is never told as news.
func (s *Service) TurnEndedUnobserved(ids.WorkspaceID) {}

// NeedsInput implements wsedges.Observer: an ask is no derived event.
func (s *Service) NeedsInput(ids.WorkspaceID) {}

// Landed implements wsedges.Observer: WS's branch landed.
func (s *Service) Landed(ws ids.WorkspaceID) {
	s.Report(Event{Kind: Landed, Workspace: wsm.Workspace{ID: ws}, unread: true})
}

// Finished implements wsedges.Observer: a workspace finishing tells its
// sources only when its branch never landed, since its landing was told at the
// edge.
func (s *Service) Finished(before wsm.Workspace, _ wsm.FinishOutcome) {
	if before.MergedAt == nil {
		s.Report(Event{Kind: FinishedWithoutLanding, Workspace: before})
	}
}

// PullRequestOwned implements wsedges.Observer: a pull request is no derived
// event.
func (s *Service) PullRequestOwned(ids.WorkspaceID, wsm.PullRequestKey) {}

// Evicted implements wsedges.Observer: an eviction is no derived event.
func (s *Service) Evicted(ids.WorkspaceID, string) {}

// ColdGated implements wsedges.Observer: a cold gate is no derived event.
func (s *Service) ColdGated(ids.WorkspaceID) {}

// Retargeted implements wsedges.Observer: a retarget derives no notice.
func (s *Service) Retargeted(wsm.ParentChange) {}

// Run delivers every reported event, in order, until ctx ends, then delivers
// every event still pending before it returns.
func (s *Service) Run(ctx context.Context, prompts prompthandler.Submitter) {
	s.loop.Run(ctx, func(ctx context.Context, event Event) { s.deliver(ctx, prompts, event) })
}

// Recipient is one source an event is told to.
type Recipient struct {
	Source ids.WorkspaceID
	// Owner is set when the source is the derived workspace's parent, which
	// owns and coordinates it.
	Owner bool
	// Branch is set when the source's branch is the one the derived workspace
	// was cut from and lands into.
	Branch bool
	// Context is set when the source's conversation was forked into it.
	Context bool
}

// Recipients answers who is told KIND about WS, once each, never its requester
// and never itself:
//
//   - its PARENT (Owner), of its creation only, and only a parent that
//     follows it. A one-shot child's landing is its parent's one update
//     (wsm.ParentFollowedEvents), so the parent is told that landing there
//     and in no other role here; any other landing or close reaches it here
//     in its other roles. A parent that does not follow it is told nothing
//     here, in any role;
//   - the workspace whose branch it lands into (Branch);
//   - its context source (Context).
func Recipients(ws wsm.Workspace, kind Kind) []Recipient {
	var out []Recipient
	if kind == Adopted {
		return nil
	}
	parentLeftOut := ws.Parent != nil && (!ws.ParentFollows || (kind == Landed && ws.OneShot))
	add := func(id *wsm.WorkspaceID, mark func(*Recipient)) {
		if id == nil || *id == ws.ID || (ws.RequestedBy != nil && *id == *ws.RequestedBy) || (parentLeftOut && *id == *ws.Parent) {
			return
		}
		for i := range out {
			if out[i].Source == *id {
				mark(&out[i])
				return
			}
		}
		out = append(out, Recipient{Source: *id})
		mark(&out[len(out)-1])
	}
	if kind == Created {
		add(ws.Parent, func(r *Recipient) { r.Owner = true })
	}
	add(ws.LandsInto, func(r *Recipient) { r.Branch = true })
	add(ws.ContextFrom, func(r *Recipient) { r.Context = true })
	return out
}

// deliver tells EVENT to each of its recipients.
func (s *Service) deliver(ctx context.Context, prompts prompthandler.Submitter, event Event) {
	if event.unread {
		record, err := s.deps.Workspaces.Workspace(ctx, event.Workspace.ID)
		if err != nil {
			s.deps.Log.Global().Error(op, "could not read the workspace a derived event is about; its sources are not told", dlog.WithCause(eventFields(event), err))
			return
		}
		event.Workspace, event.unread = record, false
	}
	for _, told := range Recipients(event.Workspace, event.Kind) {
		s.notify(ctx, prompts, told, event)
	}
	if (event.Kind == Created || event.Kind == Adopted) && event.Workspace.ParentFollows {
		s.tellFamily(ctx, prompts, event)
	}
}

// tellFamily tells a followed child's open followed siblings about it, and (at
// creation only, since a retarget notice already tells the adopted child)
// tells the child its parent and those siblings. A child with no such
// siblings needs no notice.
func (s *Service) tellFamily(ctx context.Context, prompts prompthandler.Submitter, event Event) {
	log := s.deps.Log.Global()
	fields := eventFields(event)
	all, err := s.deps.Workspaces.ListWorkspaces(ctx)
	if err != nil {
		log.Error(op, "could not list the workspaces to find a child's siblings; they are not told", dlog.WithCause(fields, err))
		return
	}
	ws := event.Workspace
	siblings := followedSiblings(all, ws)
	if len(siblings) == 0 {
		return
	}
	if !s.deps.FamilyNotices {
		for range siblings {
			s.deps.Notices.CountSuppressedNotice(BriefSibling)
		}
		if event.Kind == Created {
			s.deps.Notices.CountSuppressedNotice(BriefChild)
		}
		fields["siblings"] = len(siblings)
		log.Info(op, "family notices are off, so neither the child's siblings nor the child are told of its family", fields)
		return
	}
	parent, err := s.deps.Workspaces.Workspace(ctx, *ws.Parent)
	if err != nil {
		log.Error(op, "could not read a child's parent; its siblings are not told", dlog.WithCause(fields, err))
		return
	}
	composer := briefprompt.Composer{Briefs: s.deps.Briefs, MintKey: s.deps.MintKey, Meter: s.deps.Notices}
	submit := func(to ids.WorkspaceID, brief string, values map[string]string) {
		fields := dlog.Context{"workspace": string(ws.ID), "event": event.Kind.String(), "told": string(to), "brief": brief}
		turn, err := composer.Submit(ctx, prompts, to, brief, values, "derived-workspace-notice", OriginDerived)
		if err != nil {
			log.Error(op, "could not tell a family member about a child; it is not told", dlog.WithCause(fields, err))
			return
		}
		fields["turn"] = string(turn)
		log.Info(op, "told a family member about a child", fields)
	}
	for _, sib := range siblings {
		submit(sib.ID, BriefSibling, map[string]string{"sibling": ws.Name, "parent": parent.Name})
	}
	if event.Kind == Created {
		submit(ws.ID, BriefChild, map[string]string{"parent": parent.Name, "siblings": strings.Join(quotedNames(siblings), ", ")})
	}
}

// notify composes and submits one notice, unless the source is closed or
// its finish stands.
func (s *Service) notify(ctx context.Context, prompts prompthandler.Submitter, told Recipient, event Event) {
	log := s.deps.Log.Global()
	fields := eventFields(event)
	fields["source"], fields["owner"], fields["context"] = string(told.Source), told.Owner, told.Context
	source, err := s.deps.Workspaces.Workspace(ctx, told.Source)
	if err != nil {
		log.Error(op, "could not read a derived workspace's source; it is not told", dlog.WithCause(fields, err))
		return
	}
	if source.Finished {
		log.Info(op, "a derived workspace's source is closed; it runs no session to tell", fields)
		return
	}
	// A SOURCE WHOSE FINISH STANDS IS NOT TOLD: its agent asked to finish and
	// the daemon carries that out once nothing blocks it, and a notice turn
	// would be the one thing blocking it. The event is what a standing finish
	// waits on (its child finishing), so the standing finishes judge it on
	// the same edge; told here, the notice's turn and that judgment raced,
	// and the finish lost whenever the notice's submission ran first.
	if source.FinishRequest != nil {
		log.Info(op, "a derived workspace's source has a finish standing; it is not told, so no turn blocks the finish", fields)
		return
	}
	turn, err := briefprompt.Composer{Briefs: s.deps.Briefs, MintKey: s.deps.MintKey, Meter: s.deps.Notices}.
		Submit(ctx, prompts, told.Source, BriefDerived, DerivedValues(told, event), "derived-workspace-notice", OriginDerived)
	switch briefprompt.StepOf(err) {
	case briefprompt.StepCompose:
		log.Error(op, "could not compose a derived workspace notice; the source is not told", dlog.WithCause(fields, err))
		return
	case briefprompt.StepMint:
		log.Error(op, "could not mint a derived workspace notice's idempotency key; the source is not told", dlog.WithCause(fields, err))
		return
	case briefprompt.StepSubmit:
		log.Error(op, "could not submit a derived workspace notice to its source", dlog.WithCause(fields, err))
		return
	}
	fields["turn"], fields["origin"] = string(turn), OriginDerived.String()
	log.Info(op, "told a source workspace about a workspace derived from it", fields)
}

// DerivedValues are the derived brief's placeholders.
func DerivedValues(told Recipient, event Event) map[string]string {
	name := event.Workspace.Name
	return map[string]string{
		"label":    "workspace `" + name + "`: " + kindWords(event.Kind),
		"derived":  name,
		"relation": relationWords(told),
		"event":    eventSentence(event),
	}
}

func kindWords(k Kind) string {
	switch k {
	case Created:
		return "created"
	case Landed:
		return "landed"
	case FinishedWithoutLanding:
		return "finished without landing"
	case Adopted:
		return "adopted"
	}
	panic("workspacenotice: undeclared event kind")
}

func relationWords(told Recipient) string {
	var parts []string
	if told.Owner {
		parts = append(parts, "is a child of this workspace")
	}
	if told.Branch {
		parts = append(parts, "was cut from this workspace's branch and lands into it")
	}
	if told.Context {
		parts = append(parts, "was created with this conversation forked")
	}
	switch len(parts) {
	case 0:
		panic("workspacenotice: a recipient told with no relation")
	case 1:
		return parts[0]
	}
	return strings.Join(parts[:len(parts)-1], ", ") + " and " + parts[len(parts)-1]
}

func eventSentence(event Event) string {
	switch event.Kind {
	case Created:
		return "It was just created, at branch `" + event.Workspace.Branch + "`."
	case Landed:
		return "Its branch `" + event.Workspace.Branch + "` just landed."
	case FinishedWithoutLanding:
		return "It just finished without its branch `" + event.Workspace.Branch + "` landing."
	case Adopted:
		return "It was just adopted under a parent."
	}
	panic("workspacenotice: undeclared event kind")
}

func eventFields(event Event) dlog.Context {
	return dlog.Context{"workspace": string(event.Workspace.ID), "event": event.Kind.String(),
		"owner": ids.Optional(event.Workspace.Parent), "context_from": ids.Optional(event.Workspace.ContextFrom),
		"requested_by": ids.Optional(event.Workspace.RequestedBy)}
}
