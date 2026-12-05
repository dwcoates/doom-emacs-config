/**
 * roster-families — how a test roster carries its rows' families, its spaces
 * and its tabs, in the one shape the daemon sends (frontend.v1.WorkspaceRoster):
 * the shared `frontend.v1.RosterRow` holds no family, so each list wraps it in
 * its own row type with the children nested there, each open row states its
 * own tab, and a space is its lead's open row carrying the space's header
 * (frontend.v1.RosterOpenRow.space), its members its children.
 *
 * THE ONE PLACE TEST ROSTERS GET THEIR FAMILIES, SPACES AND TABS, for the
 * sidebar unit harness (`test/sidebar/harness.ts`) and the integration
 * fixtures (`test/integration/fixtures.ts`) alike, so the two cannot build a
 * family or number a tab two ways.
 */
import { create, type MessageInitShape } from "@bufbuild/protobuf";
import {
  RosterBacklogRowSchema,
  RosterOpenRowChildrenFoldSchema,
  RosterOpenRowRepositoryBlockSchema,
  RosterOpenRowSchema,
  RosterOpenRowFoldCoverSchema,
  RosterOpenRowSpaceSchema,
  RosterOpenRowTabSchema,
  RosterRowSchema,
  RosterSectionMenuSchema,
  type RosterBacklogRow,
  type RosterSectionMenu,
  type RosterOpenRow,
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
 * A row with children carries their fold, expanded, as the daemon sets it on
 * every row with a child (frontend.v1.RosterOpenRow.children_fold).
 */
export function openRow(row: RosterRow): RosterOpenRow {
  const children = (familyOf.get(row) ?? []).map(openRow);
  return create(RosterOpenRowSchema, {
    row,
    tab: { tab: { case: "folded", value: {} } },
    foldCover: { cover: { case: "uncovered", value: {} } },
    children,
    ...(children.length === 0 ? {} : { childrenFold: { fold: { case: "expanded", value: {} } } }),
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
 * rows as open rows (frontend.v1.RosterOpenRow.repository_blocks). A row that
 * gains its first child this way gains its children fold, expanded. Answers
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
  if (open.childrenFold === undefined && blocks.length > 0) {
    open.childrenFold = create(RosterOpenRowChildrenFoldSchema, { fold: { case: "expanded", value: {} } });
  }
  return open;
}

/** The kind of space a test space is, as frontend.v1.RosterOpenRowSpace.kind spells it. */
export type TestSpaceKind = MessageInitShape<typeof RosterOpenRowSpaceSchema>["kind"];

/** What a test space's header is: its name, its kind, and how its lead's tab and fold stand. */
export interface TestSpace {
  name: string;
  kind: TestSpaceKind;
  /** The space's fold is collapsed; expanded unless said. Carried only by a lead with a member. */
  collapsed?: boolean;
  /** The fold indicator: how many workspaces the collapsed fold hides; none unless said. */
  foldHides?: number;
  /** The lead takes a tab, numbered like a row's; untabbed unless said. */
  tabbed?: boolean;
}

/**
 * LEAD as the header of SPACE, its members MEMBERS (open rows, which may be
 * other spaces' headers) as its children (frontend.v1.RosterOpenRow.space).
 * It carries its fold exactly when it has a member, as the daemon sets it,
 * and its tab is UNTABBED unless SPACE says its lead takes one. Answers the
 * lead's open row.
 */
export function spaceRow(lead: RosterRow, space: TestSpace, members: readonly RosterOpenRow[]): RosterOpenRow {
  if ((familyOf.get(lead) ?? []).length > 0) throw new Error("a space's lead takes its members as its children, not a recorded family");
  return create(RosterOpenRowSchema, {
    row: lead,
    tab: { tab: space.tabbed === true ? { case: "folded", value: {} } : { case: "untabbed", value: {} } },
    foldCover: { cover: { case: "uncovered", value: {} } },
    children: [...members],
    space: { name: { text: space.name }, kind: space.kind },
    ...(members.length === 0
      ? {}
      : { childrenFold: { fold: space.collapsed === true ? { case: "collapsed", value: {} } : { case: "expanded", value: {} } } }),
    ...(space.foldHides === undefined ? {} : { foldHides: { workspaces: space.foldHides } }),
  });
}

/**
 * ROW as a backlogged row, which stands alone: a move into the backlog clears
 * the workspace's parent, so a row given a family is a broken fixture.
 */
export function backlogRow(row: RosterRow): RosterBacklogRow {
  if ((familyOf.get(row) ?? []).length > 0) throw new Error("a backlogged row has no family");
  return create(RosterBacklogRowSchema, { row });
}

/** Whether OPEN's children fold is collapsed. */
function collapsed(open: RosterOpenRow): boolean {
  return open.childrenFold?.fold.case === "collapsed";
}

/** Whether OPEN is a subsection-kind space's header, which no fold above it covers. */
function subsectionHeader(open: RosterOpenRow): boolean {
  const kind = open.space?.kind.case;
  return kind !== undefined && kind !== "repository";
}

/**
 * Number the tabs of the Open section's tree, its repositories' leads SPACES,
 * in the Open section's walk: each row before its family, every space's
 * header in its place. A header whose lead takes no tab stays UNTABBED.
 * LISTED, when given, names the drawn tabs first to last, each numbered by its
 * place there and every other row folded; otherwise every row no collapsed
 * fold covers is numbered 1, 2, ... and a covered one is folded, as the daemon
 * numbers them: a collapsed fold covers every row beneath it but a
 * subsection's header, whose own rows answer only to its own fold.
 */
export function numberTabs(spaces: readonly RosterOpenRow[], listed?: readonly string[]): void {
  let next = 0;
  const visit = (open: RosterOpenRow, folded: boolean): void => {
    if (open.tab?.tab.case !== "untabbed") {
      const id = open.row?.workspace?.workspace?.id ?? "";
      const at = listed === undefined ? (folded ? -1 : next++) : listed.indexOf(id);
      open.tab = create(
        RosterOpenRowTabSchema,
        at < 0 ? { tab: { case: "folded", value: {} } } : { tab: { case: "numbered", value: { number: at + 1 } } },
      );
    }
    const below = folded || collapsed(open);
    for (const child of open.children) {
      if (subsectionHeader(child)) {
        visit(child, false);
        continue;
      }
      visit(child, below);
    }
    for (const block of open.repositoryBlocks) block.rows.forEach((child) => visit(child, below));
  };
  for (const space of spaces) visit(space, false);
}

/** A bare lead's row: its workspace ID, and nothing a header draws. */
function leadRow(id: string): RosterRow {
  return create(RosterRowSchema, { workspace: { workspace: { id, dir: `/w/${id}` } }, current: { current: false } });
}

/**
 * Repository REPO's space, its lead `lead-<repo>` with a bare row, its
 * members MEMBERS (open rows, subsection headers among them), for a test that
 * reads the tree rather than draws it.
 */
export function repositoryLead(repo: string, members: readonly RosterOpenRow[]): RosterOpenRow {
  return spaceRow(
    leadRow(`lead-${repo}`),
    {
      name: repo,
      kind: {
        case: "repository",
        value: { key: { repository: { id: repo, dir: `/repo/${repo}` } }, divergence: { state: { case: "pending", value: {} } } },
      },
    },
    members,
  );
}

/** Subsection ID's space, its lead ID with a bare row, its members MEMBERS. */
export function subsectionLead(id: string, members: readonly RosterOpenRow[]): RosterOpenRow {
  return spaceRow(leadRow(id), { name: id, kind: { case: "subsection", value: { key: { subsectionId: id } } } }, members);
}

/** Which of Open, Recently Merged and Backlog a test roster shows. */
export type TestShownSection = "open" | "recentlyMerged" | "backlog";

/**
 * The section heading's menu showing SHOWN, its three options in the order
 * the daemon draws them, the shown one checked (frontend.v1.RosterSectionMenu).
 */
export function sectionMenu(shown: TestShownSection = "open"): RosterSectionMenu {
  const options: Array<[TestShownSection, string]> = [
    ["open", "Open"],
    ["recentlyMerged", "Recently Merged"],
    ["backlog", "Backlog"],
  ];
  return create(RosterSectionMenuSchema, {
    shown: { section: { case: shown, value: {} } },
    options: options.map(([section, label]) => ({
      label: { text: label },
      section: { section: { case: section, value: {} } },
      ...(section === shown ? { shown: {} } : {}),
    })),
  });
}
