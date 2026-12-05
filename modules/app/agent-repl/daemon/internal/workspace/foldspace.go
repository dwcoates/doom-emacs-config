package workspace

import (
	"context"
	"errors"
	"fmt"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// The operations a space's fold records carry, one per kind of space.
const (
	opFoldRepository = "daemon.workspace.fold_repository"
	opFoldSubsection = "daemon.workspace.fold_subsection"
	opFoldChildren   = "daemon.workspace.fold_children"
)

// FoldRequester is who asked for a fold: the rpc it came by, and the request
// id its client sent with it (empty when the client sent none). Every fold's
// records carry it, so a fold that stood sessions down is never anonymous.
type FoldRequester struct {
	RPC       string
	RequestID string
}

// context is the requester as a fold's records carry it.
func (r FoldRequester) context() dlog.Context {
	return dlog.Context{"requested_by_rpc": r.RPC, "request_id": r.RequestID}
}

// FoldSpace records whether the space workspace LEAD leads is folded (its
// children fold), then republishes the roster: the sidebar hides the rows the
// fold covers and the Emacs tab bar folds their tabs, both off the one pushed
// fold. EVERY KIND OF SPACE FOLDS HERE (docs/PLAN-sidebar-spaces-and-leads.md,
// B1): a repository's, a subsection's, the one-shots', the merge queue's and
// a parent workspace's children. COLLAPSING HIDES THE SPACE'S OPEN
// WORKSPACES and stands down the sessions of those it does not spare
// (foldTabs); EXPANDING starts nothing, the editor asks with OpenTabs. A
// COLLAPSE IS NEVER REFUSED: one over the current workspace selects the lead
// as it folds (recordFold). An unknown workspace is refused
// unknown_workspace.
func (v *verbs) FoldSpace(ctx context.Context, lead ids.WorkspaceID, folded bool, requester FoldRequester) error {
	log := v.deps.Log.Global().With(dlog.Merge(dlog.Context{"workspace": string(lead), "folded": folded}, requester.context()))
	record, err := v.deps.DB.Workspace(ctx, lead)
	if err != nil {
		if errors.Is(err, wsm.ErrNotFound) {
			return refuseWith(log, "UpdateSidebarView", ArmUnknownWorkspace, fmt.Sprintf("no workspace %q is registered", lead), true, nil)
		}
		log.Error(opFoldChildren, "could not read the workspace whose space is folded; nothing was recorded", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("fold the space of %q: read the workspace: %w", lead, err)
	}
	return v.foldTabs(ctx, log, v.spaceFold(ctx, record, folded))
}

// FoldRepositorySpace folds the space REPO's lead leads, exactly as FoldSpace
// naming that lead does. It is the fold THE BUILD BEFORE SPACES asks by naming
// the repository (agentrepl.v1.SidebarViewFoldSection.repository,
// agentrepl.v1.FoldRepository), served for one release so that build folds
// through a handover. The caller has resolved REPO as registered, and a
// registered repository always holds its lead (wsm's spaces.go), so one
// without is a broken store: recorded at ERROR and answered as a failure.
func (v *verbs) FoldRepositorySpace(ctx context.Context, repo ids.RepoID, folded bool, requester FoldRequester) error {
	log := v.deps.Log.Global().With(dlog.Merge(dlog.Context{"repository": string(repo), "folded": folded}, requester.context()))
	lead, found, err := v.deps.DB.LeadOf(ctx, wsm.SpaceRepository, repo)
	if err != nil {
		log.Error(opFoldRepository, "could not read the repository's lead; nothing was recorded", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("fold the space of repository %q: read its lead: %w", repo, err)
	}
	if !found {
		log.Error(opFoldRepository, "a registered repository holds no lead of its own space; nothing was recorded", dlog.Context{
			"invariant_violation": "every registered repository holds its lead"})
		return fmt.Errorf("fold the space of repository %q: %w", repo, wsm.ErrNoRepositoryLead)
	}
	return v.FoldSpace(ctx, lead.Workspace, folded, requester)
}

// FoldSubsectionSpace folds the space subsection SUB is, exactly as FoldSpace
// naming its lead does: a subsection's id is its lead's workspace id. It is
// the fold THE BUILD BEFORE SPACES asks by naming the subsection
// (agentrepl.v1.SidebarViewFoldSection.subsection), served for one release.
// An id that names no subsection's or one-shots' lead is refused
// unknown_subsection, so the arm never folds another kind of space.
func (v *verbs) FoldSubsectionSpace(ctx context.Context, sub ids.SubsectionID, folded bool, requester FoldRequester) error {
	log := v.deps.Log.Global().With(dlog.Merge(dlog.Context{"subsection": string(sub), "folded": folded}, requester.context()))
	record, err := v.deps.DB.Workspace(ctx, ids.WorkspaceID(sub))
	switch {
	case errors.Is(err, wsm.ErrNotFound):
		return refuse(log, "UpdateSidebarView", ArmUnknownSubsection, fmt.Sprintf("no subsection %q is registered", sub), true)
	case err != nil:
		log.Error(opFoldSubsection, "could not read the subsection's lead; nothing was recorded", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("fold subsection %q: read its lead: %w", sub, err)
	case record.Leads != wsm.SpaceSubsection && record.Leads != wsm.SpaceOneShots:
		return refuse(log, "UpdateSidebarView", ArmUnknownSubsection,
			fmt.Sprintf("workspace %q leads no subsection (it leads %q)", sub, record.Leads), true)
	}
	return v.foldTabs(ctx, log, v.spaceFold(ctx, record, folded))
}

// spaceFold is the fold of the space LEAD leads as a foldTabsSpec, by the kind
// of space it leads: each kind's fold is the lead's children fold, its write
// the kind's own, and its members and open stamp the space's
// (wsm.SpaceFoldOf).
func (v *verbs) spaceFold(ctx context.Context, lead wsm.Workspace, folded bool) foldTabsSpec {
	opened := wsm.SpaceFoldOf(lead, nil).Opened
	spec := foldTabsSpec{lead: lead.ID, folded: folded, attention: opened.Kind, target: opened.Target}
	spec.members = func(all []wsm.Workspace) wsm.FoldMembers { return wsm.SpaceFoldOf(lead, all).Members }
	switch lead.Leads {
	case wsm.SpaceRepository:
		spec.op, spec.what = opFoldRepository, "repository"
		spec.write = func() error { return v.deps.DB.SetRepositoryFolded(ctx, lead.Repo, folded) }
	case wsm.SpaceSubsection, wsm.SpaceOneShots:
		spec.op, spec.what = opFoldSubsection, "subsection"
		spec.write = func() error { return v.deps.DB.SetSubsectionFolded(ctx, ids.SubsectionID(lead.ID), folded) }
	default:
		var above []wsm.OpenedFold
		spec.op, spec.what = opFoldChildren, "workspace's children"
		spec.write = func() error {
			if folded {
				return v.deps.DB.SetChildrenFolded(ctx, lead.ID, true)
			}
			var err error
			above, err = v.deps.DB.ExpandChildrenWithAncestry(ctx, lead.ID)
			return err
		}
		spec.alsoOpened = func() []wsm.OpenedFold { return above }
	}
	return spec
}

// foldTabsSpec is one space's fold, which hides workspaces' tabs: the write,
// which workspaces it holds, and the lead a collapse over the selection
// lands on.
type foldTabsSpec struct {
	// op is the operation every record carries; what names the target's kind
	// in them, and target its id.
	op, what, target string
	// attention is the stamp an EXPAND of the fold leaves: the user opened
	// it themselves, which the deploy's fold sweep spares for an hour
	// (internal/foldsweep).
	attention wsm.AttentionKind
	// folded is the fold asked for.
	folded bool
	// write records the fold.
	write func() error
	// alsoOpened answers the other folds an expand's write opened, read after
	// it; each leaves its own attention stamp beside the target's. Nil for a
	// fold that opens only its target.
	alsoOpened func() []wsm.OpenedFold
	// members are the workspaces whose tabs the fold hides, given every
	// workspace as it stands (a subsection's membership reads none of them).
	// The lead itself is never one (spaceMembers).
	members func(all []wsm.Workspace) wsm.FoldMembers
	// lead is the workspace that leads the space: a collapse over the current
	// workspace selects it (recordFold).
	lead ids.WorkspaceID
}

// foldTabs is THE ONE PATH OF A FOLD THAT HIDES TABS: the fold recorded, the
// roster republished, and, on a collapse, every open workspace it holds
// hidden. Expanding starts nothing: the editor asks with OpenTabs.
//
// A FOLD HIDES; IT NEVER CHANGES A STATUS (owner ruling, 2026-10-25). A
// workspace its record spares (wsm.Workspace.FoldSpare: a one-shot, a merge
// pending) keeps its session. Every other one is asked to stand down
// drain.FoldStandDownDelay after the latest collapse that folded it (owner
// request, 2026-10-30: the pages go at once, the shims the delay later), and
// the stand-down gate holds that back while a turn or detached work is in
// flight, taking it only on the free edge after (drain's withheld path).
func (v *verbs) foldTabs(ctx context.Context, log dlog.Logger, spec foldTabsSpec) error {
	workspaces, members, err := v.recordFold(ctx, log, spec)
	if err != nil {
		return err
	}
	log.Info(spec.op, "recorded the {what}'s fold", dlog.Context{"what": spec.what})
	v.republishRegistry(ctx, log, spec.op)
	if !spec.folded {
		// EVERY EXPAND IS THE USER'S OWN: only the sidebar's rpcs reach a
		// fold, and the sweep never expands.
		stamps := []wsm.OpenedFold{{Kind: spec.attention, Target: spec.target}}
		if spec.alsoOpened != nil {
			stamps = append(stamps, spec.alsoOpened()...)
		}
		for _, stamp := range stamps {
			if err := v.deps.DB.StampUserAttention(ctx, stamp.Kind, stamp.Target, v.now()); err != nil {
				log.Error(spec.op, "could not stamp the user's open of the {what}", dlog.Context{"what": spec.what, "cause": err.Error(), "attention": string(stamp.Kind), "stamped": stamp.Target})
				return fmt.Errorf("stamp the open of %s %q: %w", spec.what, stamp.Target, err)
			}
		}
		return nil
	}
	hidden, spared, standingDown := []string{}, map[string]string{}, []string{}
	for _, ws := range workspaces {
		// A TOP-PRIORITY WORKSPACE STAYS VISIBLE UNDER A FOLD
		// (wsm.Workspace.TopPriority), so the fold neither hides nor stands it down.
		if !members.StandsDown(ws) || ws.TopPriority() {
			continue
		}
		hidden = append(hidden, string(ws.ID))
		if spare, ok := ws.FoldSpare(); ok {
			spared[string(ws.ID)] = string(spare)
			continue
		}
		standingDown = append(standingDown, string(ws.ID))
		v.deps.StandDowns.StandDownFolded(ws.ID)
	}
	log.Info(spec.op, "the collapsed {what}'s open workspaces are hidden; the spared keep running, the rest stand down once the fold's delay is over and they are free",
		dlog.Context{"what": spec.what, "hidden": hidden, "spared": spared, "standing_down": standingDown})
	return nil
}

// recordFold writes the fold, answering the workspaces as they stood for a
// collapse to stand down and the members of the fold (both nil for an expand).
//
// A COLLAPSE NEVER STANDS DOWN THE CURRENT WORKSPACE, AND IS NEVER REFUSED. A
// collapse of a space holding it first selects the space's lead, whose row is
// the space's header and which the fold never covers (owner rulings B8 and
// B9: a selected space shows its lead's feed). The check, the select and the
// write run under the selection lock, which every select holds while it moves
// the selection (selectCurrent), so a switch racing the collapse lands wholly
// before the check or wholly after the write: no interleaving records a
// collapse over the workspace the user has just switched to.
func (v *verbs) recordFold(ctx context.Context, log dlog.Logger, spec foldTabsSpec) ([]wsm.Workspace, wsm.FoldMembers, error) {
	var workspaces []wsm.Workspace
	var members wsm.FoldMembers
	if spec.folded {
		v.selection.Lock()
		defer v.selection.Unlock()
		listed, err := v.deps.DB.ListWorkspaces(ctx)
		if err != nil {
			log.Error(spec.op, "could not list the {what}'s workspaces; the collapse was not recorded", dlog.Context{"what": spec.what, "cause": err.Error()})
			return nil, nil, fmt.Errorf("fold %s %q: list its workspaces: %w", spec.what, spec.target, err)
		}
		members = spec.members(listed)
		for _, ws := range listed {
			if !ws.Current || !members.HoldsCurrent(&ws) {
				continue
			}
			if err := v.selectLeadOverCurrent(ctx, log, spec, ws.ID); err != nil {
				return nil, nil, err
			}
		}
		workspaces = listed
	}
	if err := spec.write(); err != nil {
		if errors.Is(err, wsm.ErrNotFound) {
			return nil, nil, refuseWith(log, "UpdateSidebarView", ArmUnknownWorkspace, fmt.Sprintf("no workspace %q leads the folded %s", spec.lead, spec.what), true, nil)
		}
		log.Error(spec.op, "could not record the {what}'s fold", dlog.Context{"what": spec.what, "cause": err.Error()})
		return nil, nil, fmt.Errorf("fold %s %q: %w", spec.what, spec.target, err)
	}
	return workspaces, members, nil
}

// selectLeadOverCurrent selects the space's lead, under the selection lock
// recordFold holds, in place of CURRENT, the current workspace the collapse
// SPEC is about to fold away. A selection that moved under the lock is a
// broken lock, and fails.
func (v *verbs) selectLeadOverCurrent(ctx context.Context, log dlog.Logger, spec foldTabsSpec, current ids.WorkspaceID) error {
	_, leadLog, err := v.owned(ctx, "SelectWorkspace", spec.lead)
	if err != nil {
		return err
	}
	applied, err := v.selectLocked(ctx, leadLog, spec.lead, &current, Switch{History: RecordSelection})
	if err != nil {
		return fmt.Errorf("fold %s %q: select its lead over %q: %w", spec.what, spec.target, current, err)
	}
	if !applied {
		log.Error(spec.op, "the selection moved under the selection lock while a collapse selected its space's lead", dlog.Context{"workspace": string(current)})
		return fmt.Errorf("fold %s %q: select its lead over %q: the selection moved under the selection lock", spec.what, spec.target, current)
	}
	leadLog.Info(spec.op, "the collapse over the current workspace selected the space's lead", dlog.Context{"what": spec.what, "from": string(current)})
	return nil
}
