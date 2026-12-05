package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"

	"agent-repld/internal/dlog"
)

// FILING A WORKSPACE INTO A SPACE (stage 3 of the spaces plan, rulings B18
// and B35). A space's members are its lead's children, so filing is the one
// move that makes a workspace a member of a space: of its repository's own
// space, of a subsection, or of the one-shots. It is what `agent-repld
// workspace set WS -parent SPACE` asks (agentrepl.v1.SetWorkspaceParent with
// a space's lead as the new parent, or a new subsection).
//
//   - The workspace leaves any family it was in and joins the space's
//     members last; its own children come with it, as a family always does.
//   - The lead never follows it, whoever asked: a workspace moved into a
//     space is never its lead's to be told of (B35).
//   - Where its merge lands is kept: filing never changes a landing.
//   - A lead is never filed, being the root of its space, and the merge
//     queue's space is joined only by joining the queue.

// ErrLeadsASpace refuses filing a workspace that leads a space.
var ErrLeadsASpace = errors.New("wsm: a lead is never filed into a space")

// ErrMergeQueueSpace refuses filing a workspace into its repository's merge
// queue space, which a merge joins.
var ErrMergeQueueSpace = errors.New("wsm: a workspace joins the merge queue space only by joining the queue")

// ErrNotASpace is a filing whose target leads no space: its caller files only
// into a space's lead, so it is a defect.
var ErrNotASpace = errors.New("wsm: the filing's target leads no space")

// SubsectionExistsError refuses making a subsection whose name an open
// subsection of the repository already carries.
type SubsectionExistsError struct {
	// Lead is the open subsection's lead.
	Lead WorkspaceID
	// Name is the name asked for, trimmed.
	Name string
}

// Error implements error.
func (e *SubsectionExistsError) Error() string {
	return fmt.Sprintf("wsm: an open subsection %q (%s) already stands", e.Name, e.Lead)
}

// Filing is where a filing puts a workspace: into an existing space, by its
// lead, or into a new subsection made with it. Exactly one is set.
type Filing struct {
	// Space is the lead of the space filed into.
	Space *WorkspaceID
	// NewSubsection is the name of a subsection made with the workspace as
	// its first member.
	NewSubsection string
	// Creator is the workspace whose agent asked, nil for the user. An
	// agent's new subsection is removed once it holds no open workspace; the
	// user's stands until the user removes it.
	Creator *WorkspaceID
}

// String spells the filing for records.
func (f Filing) String() string {
	if f.Space != nil {
		return "into the space led by " + string(*f.Space)
	}
	return "into the new subsection " + f.NewSubsection
}

// FileIntoSpace files workspace WS as FILING says, in one write, and answers
// the lead of the space it now sits in. Refusals, each writing nothing: WS
// leading a space (ErrLeadsASpace); the merge queue's space
// (ErrMergeQueueSpace); a space of another repository (ErrOtherRepository); a
// space whose lead is backlogged or closed (ParentNotOpenError); a new
// subsection's blank name (ErrBlankSubsectionName) or one an open subsection
// carries (SubsectionExistsError); an unknown workspace (ErrNotFound).
func (s *store) FileIntoSpace(ctx context.Context, ws WorkspaceID, filing Filing) (WorkspaceID, error) {
	const op = "daemon.wsm.file_into_space"
	fields := dlog.Context{"workspace": string(ws), "filing": filing.String()}
	if filing.Space == nil {
		if _, err := subsectionName(filing.NewSubsection); err != nil {
			s.log.Debug(op, "refused a blank subsection name", withError(fields, err))
			return "", err
		}
	}
	var lead WorkspaceID
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var (
			repo  RepoID
			leads string
		)
		if err := scanWorkspaceRow(ctx, tx, ws, "repo_id, leads", &repo, &leads); err != nil {
			return err
		}
		if SpaceKind(leads) != LeadsNothing {
			return fmt.Errorf("wsm: workspace %s leads its %s space: %w", ws, leads, ErrLeadsASpace)
		}
		if filing.Space == nil {
			name, err := subsectionName(filing.NewSubsection)
			if err != nil {
				return err
			}
			standing, err := optionalWorkspaceID(ctx, tx, `SELECT id FROM workspaces AS w WHERE w.repo_id = ? AND lower(w.name) = lower(?) AND `+openSubsectionLeadsWhere, repo, name)
			if err != nil {
				return err
			}
			if standing != nil {
				return &SubsectionExistsError{Lead: *standing, Name: name}
			}
			if err := detachIntoSpace(ctx, tx, ws, repo); err != nil {
				return err
			}
			var sub Subsection
			if filing.Creator != nil {
				sub, err = fileIntoNewAgentSubsection(ctx, tx, repo, name, *filing.Creator, []WorkspaceID{ws})
			} else {
				if sub, err = insertSubsection(ctx, tx, repo, SpaceSubsection, name, nil); err == nil {
					err = placeFamilies(ctx, tx, []WorkspaceID{ws}, &sub.ID, AtEnd{})
				}
			}
			lead = WorkspaceID(sub.ID)
			return err
		}
		lead = *filing.Space
		var (
			spaceRepo  RepoID
			spaceLeads string
		)
		if err := scanWorkspaceRow(ctx, tx, lead, "repo_id, leads", &spaceRepo, &spaceLeads); err != nil {
			return err
		}
		switch SpaceKind(spaceLeads) {
		case LeadsNothing:
			return fmt.Errorf("wsm: workspace %s: %w", lead, ErrNotASpace)
		case SpaceMergeQueue:
			return ErrMergeQueueSpace
		}
		if spaceRepo != repo {
			return ErrOtherRepository
		}
		if err := requireOpenParent(ctx, tx, lead); err != nil {
			return err
		}
		if err := detachIntoSpace(ctx, tx, ws, repo); err != nil {
			return err
		}
		var into *SubsectionID
		if SpaceKind(spaceLeads) != SpaceRepository {
			sub := SubsectionID(lead)
			into = &sub
		}
		return placeFamilies(ctx, tx, []WorkspaceID{ws}, into, AtEnd{})
	})
	if err != nil {
		return "", err
	}
	return lead, nil
}

// detachIntoSpace makes WS, of REPO, a member of its repository's own space
// inside TX, its lead not following it, leaving any family it was in, so a
// placement then files WS and its own children alone (placeFamilies files a
// family's root).
func detachIntoSpace(ctx context.Context, tx *sql.Tx, ws WorkspaceID, repo RepoID) error {
	lead, err := repositoryLead(ctx, tx, repo)
	if err != nil {
		return err
	}
	return writeParent(ctx, tx, ws, ParentEdge{Parent: &lead})
}
