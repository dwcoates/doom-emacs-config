package wsm

import (
	"context"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// The standings a workspace is counted under (WorkspaceCount.Standing): a
// closed workspace is closed whether or not it is also backlogged.
const (
	StandingOpen       = "open"
	StandingBacklogged = "backlogged"
	StandingClosed     = "closed"
)

// WorkspaceCount is how many of the roster's members (listRosterMembers) one
// repository holds in one standing.
type WorkspaceCount struct {
	// Repository is the repository's name, the zettel home's included.
	Repository string
	// Standing is StandingOpen, StandingBacklogged or StandingClosed.
	Standing string
	Count    int
}

// workspaceCountsQuery counts, in the database, the rows listRosterMembers
// loads, so a reader that needs only the counts never decodes a row or runs a
// row's derived columns.
//
// IT EXISTS FOR THE METRICS SCRAPE (2026-12-14). The scrape counted
// workspaces by loading every one through ListWorkspaces, whose columns run
// more than ten correlated subqueries per row; over 1678 workspaces that held
// the connection for up to 1300ms when warm, and for 4407ms on 2026-12-07 as
// the machine woke from sleep with the database's pages out of memory, past
// the scrape's bound. This count took 6ms over the same database.
const workspaceCountsQuery = `SELECT repositories.name,
	CASE WHEN workspaces.closed THEN '` + StandingClosed + `' WHEN workspaces.backlogged THEN '` + StandingBacklogged + `' ELSE '` + StandingOpen + `' END AS standing,
	COUNT(*)
	FROM workspaces JOIN repositories ON repositories.id = workspaces.repo_id
	WHERE workspaces.leads NOT IN ('subsection', 'one_shots')
	GROUP BY repositories.name, standing
	ORDER BY repositories.name, standing`

// CountWorkspaces counts the roster's members (listRosterMembers), per
// repository and standing, all-or-nothing: the leads of the subsections and
// the one-shots spaces, which ListWorkspaces loads too, are not counted. A
// repository and standing with no workspace has no count.
func (s *store) CountWorkspaces(ctx context.Context) ([]WorkspaceCount, error) {
	var out []WorkspaceCount
	err := s.read(ctx, "daemon.wsm.count_workspaces", dlog.Context{}, func(ctx context.Context) error {
		counted, err := sqlrows.ListRows(ctx, s.q(ctx), workspaceCountsQuery, func(row interface{ Scan(...any) error }) (WorkspaceCount, error) {
			var c WorkspaceCount
			err := row.Scan(&c.Repository, &c.Standing, &c.Count)
			return c, err
		})
		out = counted
		return err
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}
