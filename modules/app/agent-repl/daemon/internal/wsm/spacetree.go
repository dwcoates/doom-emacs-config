package wsm

// THE SPACE TREE, READ IN BOTH SHAPES (stage 1 of the spaces plan,
// docs/PLAN-sidebar-spaces-and-leads.md). Every space is its lead's row
// (Workspace.Leads), and a workspace filed into a space is its lead's QUIET
// child: its parent edge does not follow it (parentfollows.go). The roster
// and every reader still draw today's picture from it, so a workspace is READ
// as it was drawn before the tree:
//
//   - a quiet child of a space's lead reads as having no parent
//     (readParentColumn): it is a root of its repository, or of the
//     subsection whose lead it sits under;
//   - a root's subsection is the one it stores (subsection_id) or the
//     subsection whose lead it sits under (rootSubsectionColumn), the lead's
//     id being its subsection's id, so both shapes name one subsection.
//
// A followed child of a lead (one the main workspace or the merge queue's
// lead dispatched) keeps its parent, nested under the lead's row as today.

// memberOfSpaceW is whether the row aliased `w` sits in a space as a member:
// a quiet child of a workspace that leads a space. Every read below selects
// its row as `w`, so the rule is stated once.
const memberOfSpaceW = `(w.parent_follows = 0 AND EXISTS (SELECT 1 FROM workspaces AS lead WHERE lead.id = w.parent_id AND lead.leads <> ''))`

// readParentColumn is THE ONE READ of a workspace's parent, as a column of a
// statement over `workspaces` unaliased: its stored parent, or none for a
// member of a space (memberOfSpaceW).
const readParentColumn = `(SELECT CASE WHEN ` + memberOfSpaceW + ` THEN NULL ELSE w.parent_id END FROM workspaces AS w WHERE w.id = workspaces.id)`

// rootSubsectionColumn is THE ONE READ of a workspace's subsection, as a
// column of a statement over `workspaces`: the subsection of its ROOT, found
// by walking the read parents (readParentColumn) up from the row. The root
// stores its subsection (subsection_id), or sits under the lead of one, whose
// id is the subsection's. A child's own column is always NULL (the child
// triggers), so this is where it learns where its family sits. A parent chain
// that cycles reaches no root and reads as none; ordinary creation cannot
// make one. UNION, not UNION ALL, so a cycle ends the walk rather than
// looping.
const rootSubsectionColumn = `(WITH RECURSIVE up(id, parent_id, subsection_id, member) AS (
  SELECT w.id, w.parent_id, w.subsection_id, ` + memberOfSpaceW + ` FROM workspaces AS w WHERE w.id = workspaces.id
  UNION
  SELECT w.id, w.parent_id, w.subsection_id, ` + memberOfSpaceW + ` FROM workspaces AS w JOIN up ON w.id = up.parent_id WHERE NOT up.member
) SELECT CASE WHEN up.subsection_id IS NOT NULL THEN up.subsection_id
  WHEN up.member AND (SELECT space.leads FROM workspaces AS space WHERE space.id = up.parent_id) IN ('subsection', 'one_shots') THEN up.parent_id END
  FROM up WHERE up.parent_id IS NULL OR up.member)`

// storedRootSubsectionColumn is the subsection read as it stood BEFORE the
// space tree, FROZEN for the migration steps that ran before it (layouts 192
// and 234): the subsection a family's root stores, walking the stored
// parents. A step runs against its own layout's schema, which holds neither
// parent_follows (layout 239) nor leads (layout 240), so it never reads
// rootSubsectionColumn.
const storedRootSubsectionColumn = `(WITH RECURSIVE up(id, parent_id, subsection_id) AS (
  SELECT own.id, own.parent_id, own.subsection_id FROM workspaces AS own WHERE own.id = workspaces.id
  UNION
  SELECT anc.id, anc.parent_id, anc.subsection_id FROM workspaces AS anc JOIN up ON anc.id = up.parent_id
) SELECT subsection_id FROM up WHERE parent_id IS NULL)`
