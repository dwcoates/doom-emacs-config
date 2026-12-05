/**
 * roster-families — how a test roster carries its rows' families and tabs, in
 * the one shape the daemon sends (frontend.v1.WorkspaceRoster): the shared
 * `frontend.v1.RosterRow` holds no family, so each list wraps it in its own row
 * type with the children nested there, and each open row states its own tab.
 *
 * THE ONE PLACE TEST ROSTERS GET THEIR FAMILIES AND TABS, for the sidebar unit
 * harness (`test/sidebar/harness.ts`) and the integration fixtures
 * (`test/integration/fixtures.ts`) alike, so the two cannot build a family or
 * number a tab two ways.
 */
import { create } from "@bufbuild/protobuf";
import {
  RosterBacklogRowSchema,
  RosterOpenRowRepositoryBlockSchema,
  RosterOpenRowSchema,
  RosterOpenRowFoldCoverSchema,
  RosterOpenRowTabSchema,
  RosterRepoEntrySchema,
  type RosterBacklogRow,
  type RosterOpenRow,
  type RosterRepoEntry,
  type RosterRepoSection,
  type RosterRow,
} from "../../proto/gen/ts/frontend/v1/sidebar_pb";

/** Each row's children, as its builder was told them. */
const familyOf = new WeakMap<RosterRow, readonly RosterRow[]>();

/** Record CHILDREN as ROW's family, for `openRow` and `backlogRow` to nest. Answers ROW. */
export function withFamily(row: RosterRow, children: readonly RosterRow[]): RosterRow {
  familyOf.set(row, children);
  return row;
}

/**
 * ROW as an open row, its family nested as open rows. Its tab is FOLDED until
 * `numberTabs` numbers it, as the daemon does, in the Open section's walk. No
 * fold covers it (frontend.v1.RosterOpenRow.fold_cover) until a test says so.
 */
export function openRow(row: RosterRow): RosterOpenRow {
  return create(RosterOpenRowSchema, {
    row,
    tab: { tab: { case: "folded", value: {} } },
    foldCover: { cover: { case: "uncovered", value: {} } },
    children: (familyOf.get(row) ?? []).map(openRow),
  });
}

/** OPEN with its fold cover set to ARM (frontend.v1.RosterOpenRow.fold_cover). Answers OPEN. */
export function withCover(open: RosterOpenRow, arm: "uncovered" | "hidden" | "surfaced"): RosterOpenRow {
  open.foldCover = create(RosterOpenRowFoldCoverSchema, { cover: { case: arm, value: {} } });
  return open;
}

/** One repository block a test open row carries: its repository's id, its divider's name, its rows. */
export interface TestRepositoryBlock {
  repo: string;
  name?: string;
  rows: readonly RosterRow[];
}

/**
 * OPEN with BLOCKS appended as its repository blocks, in order, each its
 * rows as open rows (frontend.v1.RosterOpenRow.repository_blocks). Answers
 * OPEN.
 */
export function withRepositoryBlocks(open: RosterOpenRow, blocks: readonly TestRepositoryBlock[]): RosterOpenRow {
  for (const block of blocks) {
    open.repositoryBlocks.push(
      create(RosterOpenRowRepositoryBlockSchema, {
        repository: { id: block.repo, dir: `/repo/${block.repo}` },
        divider: { name: block.name ?? block.repo },
        rows: block.rows.map(openRow),
      }),
    );
  }
  return open;
}

/**
 * ROW as a backlogged row, which stands alone: a move into the backlog clears
 * the workspace's parent, so a row given a family is a broken fixture.
 */
export function backlogRow(row: RosterRow): RosterBacklogRow {
  if ((familyOf.get(row) ?? []).length > 0) throw new Error("a backlogged row has no family");
  return create(RosterBacklogRowSchema, { row });
}

/** ROWS as a repository section's row entries, one each, in order (frontend.v1.RosterRepoEntry). */
export function rowEntries(rows: readonly RosterRow[]): RosterRepoEntry[] {
  return rows.map((row) => create(RosterRepoEntrySchema, { entry: { case: "row", value: openRow(row) } }));
}

/** One repository's open-row regions, in drawn order, and whether its fold withholds them. */
export interface TabRegions {
  regions: ReadonlyArray<{ readonly rows: readonly RosterOpenRow[] } | undefined>;
  folded: boolean;
}

/**
 * SECTION's tab regions in drawn order, entry by entry: a row in no
 * subsection alone, a subsection's rows where it stands.
 */
export function sectionTabRegions(section: RosterRepoSection): TabRegions {
  return {
    regions: section.entries.map((entry) =>
      entry.entry.case === "row" ? { rows: [entry.entry.value] } : entry.entry.case === "subsection" ? entry.entry.value.openRows : undefined,
    ),
    folded: section.fold.case === "collapsed",
  };
}

/**
 * Number the tabs of REPOS' open rows in the Open section's walk: repository
 * by repository, region by region, each row before its family. LISTED, when
 * given, names the drawn tabs first to last, each numbered by its place there
 * and every other row folded; otherwise every row of an unfolded repository is
 * numbered 1, 2, ... and a folded one's are folded, as the daemon numbers them.
 */
export function numberTabs(repos: readonly TabRegions[], listed?: readonly string[]): void {
  let next = 0;
  const visit = (open: RosterOpenRow, folded: boolean): void => {
    const id = open.row?.workspace?.workspace?.id ?? "";
    const at = listed === undefined ? (folded ? -1 : next++) : listed.indexOf(id);
    open.tab = create(
      RosterOpenRowTabSchema,
      at < 0 ? { tab: { case: "folded", value: {} } } : { tab: { case: "numbered", value: { number: at + 1 } } },
    );
    open.children.forEach((child) => visit(child, folded));
    for (const block of open.repositoryBlocks) block.rows.forEach((child) => visit(child, folded));
  };
  for (const repo of repos) {
    for (const region of repo.regions) region?.rows.forEach((open) => visit(open, repo.folded));
  }
}
