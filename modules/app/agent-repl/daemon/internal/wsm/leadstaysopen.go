package wsm

// A REPOSITORY'S LEAD NEVER LEAVES THE OPEN SECTION (owner ruling,
// 2026-12-05): it is never backlogged, closed, or asked to close. Every write
// that would do so refuses it (refuseRepositoryLead, family.go), and the
// database refuses it too, so no write that misses that rule can store one.
// A repository is put away by folding its section, which keeps its lead open.

// repositoryLeadStaysOpenDDL is the layout-250 addition. It first restores
// every repository lead that is backlogged, closed or asked to close now
// (main (vivian) was backlogged), then makes such a row unrepresentable: an
// insert or an update storing one is aborted.
//
// IT IS ADDITIVE: the restore writes columns in the shapes the previous build
// reads (an open, shown workspace), and the rule refuses only the writes the
// ruling forbids. The previous build serving beside this one keeps reading
// and writing every other row as before; its own backlog, close or close
// request of a repository lead now fails loudly through its write path, and
// its registration of a new repository, which inserted the main worktree
// closed, fails the same way until it hands over.
const repositoryLeadStaysOpenDDL = `
UPDATE workspaces SET backlogged = 0, backlogged_at = NULL, backlogged_with = NULL
 WHERE leads = 'repository' AND backlogged <> 0;
UPDATE workspaces SET closed = 0, closure_at = NULL, closure_by = NULL, closure_how = NULL
 WHERE leads = 'repository' AND closed <> 0;
UPDATE workspaces SET close_requested_at = NULL, close_requested_by = NULL
 WHERE leads = 'repository' AND close_requested_at IS NOT NULL;
CREATE TRIGGER workspaces_repository_lead_stays_open_on_insert BEFORE INSERT ON workspaces
WHEN NEW.leads = 'repository' AND (NEW.backlogged <> 0 OR NEW.closed <> 0 OR NEW.close_requested_at IS NOT NULL)
BEGIN
  SELECT RAISE(ABORT, 'wsm: a repository''s lead is never backlogged or closed');
END;
CREATE TRIGGER workspaces_repository_lead_stays_open_on_update BEFORE UPDATE OF leads, backlogged, closed, close_requested_at ON workspaces
WHEN NEW.leads = 'repository' AND (NEW.backlogged <> 0 OR NEW.closed <> 0 OR NEW.close_requested_at IS NOT NULL)
BEGIN
  SELECT RAISE(ABORT, 'wsm: a repository''s lead is never backlogged or closed');
END;
`
