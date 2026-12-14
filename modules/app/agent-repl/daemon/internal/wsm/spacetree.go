package wsm

// THE SPACE TREE, READ AS THE SIDEBAR DRAWS IT (stage 1 of the spaces plan,
// docs/PLAN-sidebar-spaces-and-leads.md). Every space is its lead's row
// (Workspace.Leads), and a workspace filed into a space is its lead's QUIET
// child: its parent edge does not follow it (parentfollows.go). The roster
// and every reader still draw the repository and subsection picture from it,
// so a workspace is READ as that picture draws it:
//
//   - a quiet child of a space's lead reads as having no parent
//     (readParentColumn): it is a root of its repository, or of the
//     subsection whose lead it sits under;
//   - a root's subsection is the one whose lead it sits under
//     (rootSubsectionColumn), the lead's id being its subsection's.
//
// A followed child of a lead (one the main workspace or the merge queue's
// lead dispatched) keeps its parent, nested under the lead's row as today.

// familyParentW and familyFollowsW are the FAMILY EDGE of the row aliased
// `w`: its stored parent edge, or, while its merge stands on its queue and it
// sits in the merge queue's space (queuemembers.go), the edge it had before
// it joined. Every read of a family reads this edge, so a queued workspace
// stays its family's while only where it is drawn moves.
const (
	familyParentW  = `(CASE WHEN w.queue_joined THEN w.queue_parent_id ELSE w.parent_id END)`
	familyFollowsW = `(CASE WHEN w.queue_joined THEN w.queue_parent_follows ELSE w.parent_follows END)`
)

// memberOfSpaceW is whether the row aliased `w` sits in a space as a member:
// a quiet child of a workspace that leads a space, over its family edge.
// Every read below selects its row as `w`, so the rule is stated once.
const memberOfSpaceW = `(` + familyFollowsW + ` = 0 AND EXISTS (SELECT 1 FROM workspaces AS lead WHERE lead.id = ` + familyParentW + ` AND lead.leads <> ''))`

// readParentColumn is THE ONE READ of a workspace's parent, as a column of a
// statement over `workspaces` unaliased: its family parent, or none for a
// member of a space (memberOfSpaceW).
const readParentColumn = `(SELECT CASE WHEN ` + memberOfSpaceW + ` THEN NULL ELSE ` + familyParentW + ` END FROM workspaces AS w WHERE w.id = workspaces.id)`

// readParentFollowsColumn is THE ONE READ of whether a workspace's parent
// follows it, over its family edge, as a column of a statement over
// `workspaces` unaliased.
const readParentFollowsColumn = `(SELECT ` + familyFollowsW + ` FROM workspaces AS w WHERE w.id = workspaces.id)`

// rootSubsectionColumn is THE ONE READ of a workspace's subsection, as a
// column of a statement over `workspaces`: the subsection of its ROOT, found
// by walking the read parents (readParentColumn) up from the row, which is
// the subsection whose lead the root sits under, its id the lead's. A parent
// chain that cycles reaches no root and reads as none; ordinary creation
// cannot make one. UNION, not UNION ALL, so a cycle ends the walk rather than
// looping.
const rootSubsectionColumn = `(WITH RECURSIVE up(id, parent_id, member) AS (
  SELECT w.id, ` + familyParentW + `, ` + memberOfSpaceW + ` FROM workspaces AS w WHERE w.id = workspaces.id
  UNION
  SELECT w.id, ` + familyParentW + `, ` + memberOfSpaceW + ` FROM workspaces AS w JOIN up ON w.id = up.parent_id WHERE NOT up.member
) SELECT CASE WHEN up.member AND (SELECT space.leads FROM workspaces AS space WHERE space.id = up.parent_id) IN ('subsection', 'one_shots') THEN up.parent_id END
  FROM up WHERE up.parent_id IS NULL OR up.member)`

// workspacesByParentDDL is the layout-256 addition: the index that keeps
// whether a space stands (openSubsectionLeadW, its open members by parent) a
// keyed SEARCH inside every workspace read (workspaceSubsectionColumn),
// rather than a scan of every workspace per row.
const workspacesByParentDDL = `
CREATE INDEX workspaces_by_parent ON workspaces(parent_id, closed);
`

// workspaceSubsectionColumn is the subsection a Workspace record carries:
// rootSubsectionColumn kept only while that subsection STANDS
// (openSubsectionLeadsWhere, the very predicate listSubsections lists by),
// none otherwise. A built-in space stands only while it holds an open member,
// so the closed members of an emptied one-shots space read as in no
// subsection, exactly as the members of a deleted subsection do. That keeps
// the arrangement's promise (ReadArrangement): every subsection a workspace
// names is among its Subsections. Writes that file into a space read
// rootSubsectionColumn itself, standing or not.
const workspaceSubsectionColumn = `(SELECT w.id FROM workspaces AS w WHERE w.id = ` + rootSubsectionColumn + ` AND ` + openSubsectionLeadsWhere + `)`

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
