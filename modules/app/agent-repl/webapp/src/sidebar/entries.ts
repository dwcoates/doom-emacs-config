/**
 * entries — THE ONE WALK of the Open section's tree
 * (frontend.v1.RosterRepositoryView.spaces): one recursive tree of open rows,
 * each repository's LEAD at its root, drawn as the repository's header, its
 * members the lead's children. A row whose `space` is set is drawn as that
 * space's header in place of the standard row; every other row is the
 * standard row.
 *
 * Every reader of the tree (the drawer, the row patcher, the tab numbers, the
 * recency gutters, the drag's refs) walks it here, so none can read it in some
 * other order or accept a space where the contract puts none.
 *
 * WHERE A SPACE MAY STAND, as the contract states it
 * (frontend.v1.RosterRepositoryView.spaces, frontend.v1.RosterOpenRow.space):
 *
 *   - every root is a repository's space, and no repository's space stands
 *     anywhere else;
 *   - a subsection, the one-shots space and the merge queue's space stand
 *     beneath a repository's lead, as its children;
 *   - no other row's kin, and no repository block's row, leads a space.
 *
 * A space's header is always drawn: no fold covers it
 * (frontend.v1.RosterOpenRowFoldCover). A tree that breaks any of these is
 * malformed.
 */
import type {
  RosterOpenRow,
  RosterOpenRowSpaceMergeQueue,
  RosterRepoDivergence,
  RosterRepositoryView,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import type { RepositoryRef, WorkspaceRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { MalformedView } from "../rpc/malformed.js";
import { requireCase, requireMessage, unreachableArm } from "../rpc/strict.js";
import { pathedFamilies } from "./family.js";

/** One open row and its message path. */
export interface PathedOpenRow {
  row: RosterOpenRow;
  path: string;
}

/** What kind of space a lead leads, read off its header (frontend.v1.RosterOpenRowSpace.kind). */
export type SpaceKind =
  | { case: "repository"; repository: RepositoryRef; divergence: RosterRepoDivergence }
  | { case: "subsection"; id: string; members: number | undefined }
  | { case: "oneShots"; id: string; members: number | undefined }
  | { case: "mergeQueue"; header: RosterOpenRowSpaceMergeQueue };

/** The space a row's workspace leads, validated: its name, its kind, and its lead. */
export interface Space {
  name: string;
  kind: SpaceKind;
  lead: WorkspaceRef;
}

/** A repository's space: a space whose kind is the repository's. */
export type RepositorySpace = Space & { kind: Extract<SpaceKind, { case: "repository" }> };

/** Whether KIND is drawn as a subsection: a subsection, the one-shots or the merge queue's space. */
export function isSubsectionKind(kind: SpaceKind): boolean {
  return kind.case !== "repository";
}

/** The workspace an open row at PATH is, by its `RosterRow.workspace`. A row naming none is malformed. */
export function openRowWorkspace(row: RosterOpenRow, path: string): WorkspaceRef {
  const workspace = requireMessage(requireMessage(row.row, `${path}.row`).workspace, `${path}.row.workspace`).workspace;
  if (workspace === undefined || workspace.id === "") {
    throw new MalformedView(`${path}.row.workspace.workspace`, "an open row names no workspace");
  }
  return workspace;
}

/**
 * The space ROW (at PATH) leads, or undefined for an ordinary row. EVERY kind
 * is named; an unset kind, an empty name, or a subsection whose key names no
 * subsection is malformed.
 */
export function spaceOf(row: RosterOpenRow, path: string): Space | undefined {
  const u = row.space;
  if (u === undefined) return undefined;
  const spacePath = `${path}.space`;
  const name = requireMessage(u.name, `${spacePath}.name`).text;
  if (name === "") throw new MalformedView(`${spacePath}.name.text`, "a space's header names no space");
  const lead = openRowWorkspace(row, path);
  const arm = requireCase(u.kind, `${spacePath}.kind`);
  switch (arm.case) {
    case "repository": {
      const armPath = `${spacePath}.kind.repository`;
      const repository = requireMessage(requireMessage(arm.value.key, `${armPath}.key`).repository, `${armPath}.key.repository`);
      if (repository.id === "") throw new MalformedView(`${armPath}.key.repository.id`, "a repository's space names no repository");
      const divergence = requireMessage(arm.value.divergence, `${armPath}.divergence`);
      return { name, lead, kind: { case: "repository", repository, divergence } };
    }
    case "subsection":
    case "oneShots": {
      const armPath = `${spacePath}.kind.${arm.case}`;
      const id = requireMessage(arm.value.key, `${armPath}.key`).subsectionId;
      if (id === "") throw new MalformedView(`${armPath}.key.subsection_id`, "a subsection's space names no subsection");
      // THE COUNT IS ABSENT from a daemon of the previous build, whose
      // header the page draws with no count through a handover.
      return { name, lead, kind: { case: arm.case, id, members: arm.value.count?.members } };
    }
    case "mergeQueue":
      return { name, lead, kind: { case: "mergeQueue", header: arm.value } };
    default: {
      const other: { case: string } = arm;
      return unreachableArm(`${spacePath}.kind`, other.case);
    }
  }
}

/** What a row's nested rows are read off: its own-repository children and its repository blocks. */
export interface OpenKinOf<T> {
  children?: readonly T[];
  repositoryBlocks?: readonly { rows: readonly T[] }[];
}

/** ROW's own-repository children at ROW_PATH, in drawn order (frontend.v1.RosterOpenRow.children). */
export function openChildren<T = RosterOpenRow>(row: OpenKinOf<T>, rowPath: string): Array<{ row: T; path: string }> {
  return pathedFamilies(row.children ?? [], `${rowPath}.children`).map(({ family, path }) => ({ row: family, path }));
}

/** ROW's repository blocks' rows at ROW_PATH, block by block (frontend.v1.RosterOpenRow.repository_blocks). */
export function openBlockRows<T = RosterOpenRow>(row: OpenKinOf<T>, rowPath: string): Array<{ row: T; path: string }> {
  return (row.repositoryBlocks ?? []).flatMap((block, b) =>
    block.rows.map((child, index) => ({ row: child, path: `${rowPath}.repositoryBlocks[${b}].rows[${index}]` })),
  );
}

/**
 * ROW's open kin at ROW_PATH, in drawn order: its own-repository children,
 * then each repository block's rows, block by block
 * (frontend.v1.RosterOpenRow.repository_blocks). THE ONE STATEMENT of a row's
 * nested rows every walker reads, so none misses a block's rows. ROW is an
 * open row, or a drawn row's kin (`RowKin`).
 */
export function openKin<T = RosterOpenRow>(row: OpenKinOf<T>, rowPath: string): Array<{ row: T; path: string }> {
  return [...openChildren(row, rowPath), ...openBlockRows(row, rowPath)];
}

/**
 * ROW at ROW_PATH and its whole open family, depth-first in drawn order: each
 * row before its kin (`openKin`). THE ONE WALK of a family every reader of
 * its nested rows takes; a space's header is a row of it like any other.
 */
export function familyRows(row: RosterOpenRow, rowPath: string): PathedOpenRow[] {
  return [{ row, path: rowPath }, ...openKin(row, rowPath).flatMap((kin) => familyRows(kin.row, kin.path))];
}

/**
 * The repositories' spaces of the Open section U at PATH, in drawn order: each
 * root of the tree, its lead, with the repository's space it heads. A root
 * that leads no repository's space is malformed.
 */
export function repositorySpaces(u: RosterRepositoryView, path: string): Array<PathedOpenRow & { space: RepositorySpace }> {
  return pathedFamilies(u.spaces, `${path}.spaces`).map(({ family: row, path: rowPath }) => {
    const space = spaceOf(row, rowPath);
    if (space === undefined || space.kind.case !== "repository") {
      throw new MalformedView(`${rowPath}.space`, "a root of the Open section leads no repository's space");
    }
    return { row, path: rowPath, space: space as RepositorySpace };
  });
}

/** One member of a repository's space: a workspace's row, or a subsection's header with its own members. */
export type SpaceEntry =
  | { case: "row"; row: RosterOpenRow; path: string }
  | { case: "subsection"; row: RosterOpenRow; path: string; space: Space };

/**
 * The members of the repository space LEAD (at PATH) leads, in drawn order:
 * its own-repository children, each a workspace's row or a subsection-kind
 * space's header. Its repository blocks' rows are read by `openBlockRows`. A
 * child leading a repository's space is malformed.
 */
export function spaceEntries(lead: RosterOpenRow, path: string): SpaceEntry[] {
  return openChildren(lead, path).map(({ row, path: rowPath }) => {
    const space = spaceOf(row, rowPath);
    if (space === undefined) return { case: "row", row, path: rowPath };
    if (!isSubsectionKind(space.kind)) {
      throw new MalformedView(`${rowPath}.space.kind`, "a repository's space stands inside another space");
    }
    return { case: "subsection", row, path: rowPath, space };
  });
}

/**
 * A repository space's rows regions, in the order a region index names them:
 * its lead's workspaces' rows first (region 0), then each subsection header's
 * own children (region 1 + its index among the headers). Repository blocks
 * are no region.
 */
export function repositorySpaceRegions(lead: RosterOpenRow, path: string): PathedOpenRow[][] {
  const entries = spaceEntries(lead, path);
  return [
    entries.flatMap((entry) => (entry.case === "row" ? [{ row: entry.row, path: entry.path }] : [])),
    ...entries.flatMap((entry) => (entry.case === "subsection" ? [openChildren(entry.row, entry.path)] : [])),
  ];
}

/** One open row with its workspace's `WorkspaceRef.id`, and its message path. */
export interface WorkspaceOpenRow extends PathedOpenRow {
  id: string;
}

/**
 * Every open row of the Open section U at PATH, each with its workspace's id,
 * depth-first in drawn order: repository by repository, each lead before its
 * members, every row before its family. THE ONE READ of an open row by its
 * workspace: every painter that fills a row's slot from the push (the tab
 * numbers, the recency gutters) keys it here, and it holds every rule of where
 * a space may stand (see the file comment). A row naming no workspace, a
 * workspace with two rows, or a row with no fold cover
 * (frontend.v1.RosterOpenRow.fold_cover), is malformed.
 */
export function openRowWorkspaces(u: RosterRepositoryView, path: string): WorkspaceOpenRow[] {
  const seen = new Set<string>();
  const out: WorkspaceOpenRow[] = [];
  const visit = (row: RosterOpenRow, rowPath: string): void => {
    const id = openRowWorkspace(row, rowPath).id;
    if (seen.has(id)) throw new MalformedView(`${rowPath}.row.workspace`, `workspace ${id} has two open rows`);
    // Every open row states its standing under the folds; the drawer reads
    // an absent cover as no fold over the row (`row.ts`, `foldCoverOf`).
    requireMessage(row.foldCover, `${rowPath}.fold_cover`);
    seen.add(id);
    out.push({ id, row, path: rowPath });
  };
  const member = (row: RosterOpenRow, rowPath: string): void => {
    if (row.space !== undefined) throw new MalformedView(`${rowPath}.space`, "a space stands where only a workspace's row may");
    visit(row, rowPath);
    for (const kin of openKin(row, rowPath)) member(kin.row, kin.path);
  };
  const header = (row: RosterOpenRow, rowPath: string): void => {
    const cover = requireCase(requireMessage(row.foldCover, `${rowPath}.fold_cover`).cover, `${rowPath}.fold_cover.cover`);
    if (cover.case !== "uncovered") throw new MalformedView(`${rowPath}.fold_cover`, "a fold covers a space's header");
    visit(row, rowPath);
  };
  for (const repository of repositorySpaces(u, path)) {
    header(repository.row, repository.path);
    for (const entry of spaceEntries(repository.row, repository.path)) {
      if (entry.case === "row") {
        member(entry.row, entry.path);
        continue;
      }
      header(entry.row, entry.path);
      for (const kin of openKin(entry.row, entry.path)) member(kin.row, kin.path);
    }
    for (const kin of openBlockRows(repository.row, repository.path)) member(kin.row, kin.path);
  }
  return out;
}
