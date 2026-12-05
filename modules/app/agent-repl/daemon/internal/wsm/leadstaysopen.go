package wsm

// A REPOSITORY'S LEAD NEVER LEAVES THE OPEN SECTION (owner ruling,
// 2026-12-05): it is never backlogged, closed, or asked to close. Every write
// that would do so refuses it (refuseRepositoryLead, family.go), and once no
// earlier build serves, the database refuses it too, so no write that misses
// that rule can store one. A repository is put away by folding its section,
// which keeps its lead open.

// repositoryLeadsRestored restores every repository lead that is backlogged,
// closed or asked to close, as the two steps below both do. It clears what a
// show and a reopen clear (hideColumns, Reopen): a restored lead carries no
// projected cache lapse, which only a backlogged or closed workspace may
// (cacheLapseOf), and a closed one starts a new life, as a reopen does.
const repositoryLeadsRestored = `
UPDATE workspaces SET life = life + 1
 WHERE leads = 'repository' AND closed <> 0;
UPDATE workspaces SET backlogged = 0, backlogged_at = NULL, backlogged_with = NULL,
  closed = 0, closure_at = NULL, closure_by = NULL, closure_how = NULL,
  cache_lapses_at = NULL, cache_lapse_gated_tokens = NULL
 WHERE leads = 'repository' AND (backlogged <> 0 OR closed <> 0);
UPDATE workspaces SET close_requested_at = NULL, close_requested_by = NULL
 WHERE leads = 'repository' AND close_requested_at IS NOT NULL;
`

// repositoryLeadsRestoredDDL is the layout-250 addition: every repository
// lead that is backlogged, closed or asked to close now is restored (main
// (vivian) was backlogged).
//
// IT IS ADDITIVE: it writes columns in the shapes the previous build reads (an
// open, shown workspace) and refuses nothing, so the previous build serving
// beside this one keeps reading and writing every row as before.
const repositoryLeadsRestoredDDL = repositoryLeadsRestored

// repositoryLeadStaysOpenDDL is the layout-251 constraint: once no earlier
// build serves, the leads are restored once more (that build may have
// backlogged, closed or registered one closed meanwhile), and a row storing a
// repository's lead backlogged, closed or asked to close is refused from then
// on, inserted or updated.
//
// IT IS A CONSTRAINT (MigrationConstraint): its refusals would trip the
// previous build's own writes, so it waits until that build has ended, and it
// is idempotent, its repairs no-ops on rows in shape and its triggers made
// only when missing.
const repositoryLeadStaysOpenDDL = repositoryLeadsRestored + `
CREATE TRIGGER IF NOT EXISTS workspaces_repository_lead_stays_open_on_insert BEFORE INSERT ON workspaces
WHEN NEW.leads = 'repository' AND (NEW.backlogged <> 0 OR NEW.closed <> 0 OR NEW.close_requested_at IS NOT NULL)
BEGIN
  SELECT RAISE(ABORT, 'wsm: a repository''s lead is never backlogged or closed');
END;
CREATE TRIGGER IF NOT EXISTS workspaces_repository_lead_stays_open_on_update BEFORE UPDATE OF leads, backlogged, closed, close_requested_at ON workspaces
WHEN NEW.leads = 'repository' AND (NEW.backlogged <> 0 OR NEW.closed <> 0 OR NEW.close_requested_at IS NOT NULL)
BEGIN
  SELECT RAISE(ABORT, 'wsm: a repository''s lead is never backlogged or closed');
END;
`

// strandedCacheLapsesClearedDDL is the layout-252 addition: the projected
// cache lapse every row that is neither backlogged nor closed still carries
// is cleared. Layouts 250 and 251, as they first shipped, restored a lead
// and left its lapse standing, a shape the workspace decoder refuses, so no
// workspace could be listed (2026-12-05, main (vivian)).
//
// IT IS ADDITIVE: it repairs rows into a shape every build reads.
const strandedCacheLapsesClearedDDL = `
UPDATE workspaces SET cache_lapses_at = NULL, cache_lapse_gated_tokens = NULL
 WHERE backlogged = 0 AND closed = 0 AND (cache_lapses_at IS NOT NULL OR cache_lapse_gated_tokens IS NOT NULL);
`
