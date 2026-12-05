/**
 * entries — THE ONE READ of a repository section's body
 * (frontend.v1.RosterRepoSection.entries): its rows in no subsection and its
 * subsections, INTERLEAVED in drawn order, so a subsection may stand between
 * two rows. Every reader of a section (the drawer, the row patcher, the tab
 * numbers, the drag's refs) walks it here, so none can read the two kinds
 * in some other order.
 */
import type {
  RosterOpenRow,
  RosterOpenRows,
  RosterRepoSection,
  RosterRepositoryView,
  RosterSubsection,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { MalformedView } from "../rpc/malformed.js";
import { requireCase, requireMessage, unreachableArm } from "../rpc/strict.js";
import { pathedFamilies } from "./family.js";

/** One open row and its message path. */
export interface PathedOpenRow {
  row: RosterOpenRow;
  path: string;
}

/** One entry of a section's body, validated, with its message path. */
export type RepoEntry =
  | { case: "row"; row: RosterOpenRow; path: string }
  | { case: "subsection"; subsection: RosterSubsection; path: string };

/** U's entries in drawn order; an entry on no arm is malformed. */
export function repoEntries(u: RosterRepoSection, path: string): RepoEntry[] {
  return u.entries.map((entry, index) => {
    const entryPath = `${path}.entries[${index}]`;
    const arm = requireCase(entry.entry, `${entryPath}.entry`);
    switch (arm.case) {
      case "row":
        return { case: "row", row: arm.value, path: `${entryPath}.row` };
      case "subsection":
        return { case: "subsection", subsection: arm.value, path: `${entryPath}.subsection` };
      default: {
        const other: { case: string } = arm;
        return unreachableArm(`${entryPath}.entry`, other.case);
      }
    }
  });
}

/** U's top-level rows in no subsection, in drawn order. */
export function unsectionedRows(u: RosterRepoSection, path: string): PathedOpenRow[] {
  return repoEntries(u, path).flatMap((entry) => (entry.case === "row" ? [{ row: entry.row, path: entry.path }] : []));
}

/** U's subsections, in drawn order. */
export function sectionSubsections(u: RosterRepoSection, path: string): Array<{ subsection: RosterSubsection; path: string }> {
  return repoEntries(u, path).flatMap((entry) =>
    entry.case === "subsection" ? [{ subsection: entry.subsection, path: entry.path }] : [],
  );
}

/** ROWS' top-level rows, each with its path under PATH. */
export function pathedOpenRows(rows: RosterOpenRows, path: string): PathedOpenRow[] {
  return pathedFamilies(rows.rows, `${path}.rows`).map((entry, index) => ({ row: rows.rows[index], path: entry.path }));
}

/**
 * A section's rows regions, in the order a region index names them: its
 * rows in no subsection first (region 0), then each subsection's (region 1 +
 * its index among the subsections).
 */
export function repoSectionRegions(u: RosterRepoSection, path: string): PathedOpenRow[][] {
  return [
    unsectionedRows(u, path),
    ...sectionSubsections(u, path).map(({ subsection, path: subPath }) =>
      pathedOpenRows(requireMessage(subsection.openRows, `${subPath}.open_rows`), `${subPath}.open_rows`),
    ),
  ];
}

/** What a row's nested rows are read off: its own-repository children and its repository blocks. */
export interface OpenKinOf<T> {
  children?: readonly T[];
  repositoryBlocks?: readonly { rows: readonly T[] }[];
}

/**
 * ROW's open kin at ROW_PATH, in drawn order: its own-repository children,
 * then each repository block's rows, block by block
 * (frontend.v1.RosterOpenRow.repository_blocks). THE ONE STATEMENT of a row's
 * nested rows every walker reads, so none misses a block's rows. ROW is an
 * open row, or a drawn row's kin (`RowKin`).
 */
export function openKin<T = RosterOpenRow>(row: OpenKinOf<T>, rowPath: string): Array<{ row: T; path: string }> {
  return [
    ...(row.children ?? []).map((child, index) => ({ row: child, path: `${rowPath}.children[${index}]` })),
    ...(row.repositoryBlocks ?? []).flatMap((block, b) =>
      block.rows.map((child, index) => ({ row: child, path: `${rowPath}.repositoryBlocks[${b}].rows[${index}]` })),
    ),
  ];
}

/**
 * ROW at ROW_PATH and its whole open family, depth-first in drawn order: each
 * row before its kin (`openKin`). THE ONE WALK of a family every reader of
 * its nested rows takes.
 */
export function familyRows(row: RosterOpenRow, rowPath: string): PathedOpenRow[] {
  return [{ row, path: rowPath }, ...openKin(row, rowPath).flatMap((kin) => familyRows(kin.row, kin.path))];
}

/** Every open row U draws, depth-first in drawn order: entry by entry, each row before its family. */
export function sectionOpenRows(u: RosterRepoSection, path: string): PathedOpenRow[] {
  return repoEntries(u, path).flatMap((entry) =>
    entry.case === "row"
      ? familyRows(entry.row, entry.path)
      : pathedOpenRows(requireMessage(entry.subsection.openRows, `${entry.path}.open_rows`), `${entry.path}.open_rows`).flatMap(
          ({ row, path: rowPath }) => familyRows(row, rowPath),
        ),
  );
}

/** One open row with its workspace's `WorkspaceRef.id`, and its message path. */
export interface WorkspaceOpenRow extends PathedOpenRow {
  id: string;
}

/**
 * Every open row of the Open section U, each with its workspace's id, depth-first
 * in drawn order (`sectionOpenRows`, section by section). THE ONE READ of an
 * open row by its workspace: every painter that fills a row's slot from the
 * push (the tab numbers, the recency gutters) keys it here. A row naming no
 * workspace, a workspace with two rows, or a row with no fold cover
 * (frontend.v1.RosterOpenRow.fold_cover), is malformed.
 */
export function openRowWorkspaces(u: RosterRepositoryView, path: string): WorkspaceOpenRow[] {
  const seen = new Set<string>();
  return u.sections.flatMap((section, s) =>
    sectionOpenRows(section, `${path}.sections[${s}]`).map(({ row, path: rowPath }) => {
      const id = requireMessage(requireMessage(row.row, `${rowPath}.row`).workspace, `${rowPath}.row.workspace`).workspace?.id;
      if (id === undefined) throw new MalformedView(`${rowPath}.row.workspace.workspace`, "an open row names no workspace");
      if (seen.has(id)) throw new MalformedView(`${rowPath}.row.workspace`, `workspace ${id} has two open rows`);
      // Every open row states its standing under the folds; the drawer reads
      // an absent cover as no fold over the row (`row.ts`, `foldCoverOf`).
      requireMessage(row.foldCover, `${rowPath}.fold_cover`);
      seen.add(id);
      return { id, row, path: rowPath };
    }),
  );
}
