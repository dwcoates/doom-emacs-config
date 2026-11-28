/**
 * roster-streams — THE CLIENT'S COPY OF THE ROSTER (frontend.v1.RosterPush;
 * owner ruling, 2026-11-27, replacing the 2026-11-16 ruling that every stream
 * is carried whole).
 *
 * The roster is four streams on one push: the workspaces, the merge queue,
 * the Recently Merged summary and the closed rows. A stream a push carries is
 * that stream's new snapshot and REPLACES the copy held here, and a stream a
 * push leaves out is UNCHANGED, never empty. The WORKSPACES stream splits
 * once more: its tree states structure with each row reduced to its identity,
 * and each row's content rides in the push's `rows`, so a change to one row
 * sends that row alone. This file JOINS them: what is held and handed on is
 * always the whole tree with every row whole.
 *
 * A PUSH IS WHOLE OR A CHANGE (`RosterPush.basis`). The first push of a
 * subscription is whole: every stream and a row for every node. Every later
 * push is a change that names the revision it applies to. A change whose base
 * is not the revision held cannot be applied (`RosterGap`), and the caller
 * opens the stream again, whose first push is whole: the gap is never
 * repaired in place.
 *
 * A WHOLE PUSH THAT BREAKS ITS CONTRACT (a stream missing, a node with no row)
 * is refused whole (a `MalformedView`, which the stream pipeline logs and
 * files as an unreadable frame), and nothing of it is kept: a later change
 * then finds no baseline and is a gap, until the stream is opened again. A
 * run that ends forgets its copy (`reset`), so the next run's first push is
 * its baseline.
 *
 * EVERY SNAPSHOT A PUSH CARRIES IS APPLIED BEFORE ANYTHING IS DRAWN: `apply`
 * answers one immutable `RosterStreams` holding every stream as of the push,
 * so a drawing never holds one side of a transition between streams without
 * the other (the daemon moves a workspace between streams in one push).
 *
 * THE REVISION IS THE PUSH'S (`RosterPush.revision`): holding the push at R
 * is holding the whole roster as of R, which is what a verb's answered
 * revision is compared against.
 */
import type {
  RosterBacklogRow,
  RosterClosedRows,
  RosterMergedSection,
  RosterMergeQueueSection,
  RosterOpenRow,
  RosterPush,
  RosterRow,
  WorkspaceRoster,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import type { WatchWorkspaceRosterResponse } from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_workspace_roster_pb";
import { createLogger } from "../log.js";
import { MalformedView } from "../rpc/malformed.js";
import { requireCase, requireMessage, unreachablePushArm } from "../rpc/strict.js";

const log = createLogger("webapp.sidebar.roster-streams");

/** Every stream of the roster as of one push: what the client holds and draws. */
export interface RosterStreams {
  /** The push's revision: every stream here is the daemon's as of it. */
  readonly revision: bigint;
  /** The WORKSPACES stream: open and backlogged workspaces, threads, selection, the rail's chrome. */
  readonly workspaces: WorkspaceRoster;
  /** The MERGE QUEUE stream: every repository's active queue. */
  readonly mergeQueue: RosterMergeQueueSection;
  /** The RECENTLY MERGED stream: the band's summary, never a merged row. */
  readonly recentlyMerged: RosterMergedSection;
  /** The CLOSED stream: the closed, never-merged rows, drawn by no rail section. */
  readonly closed: RosterClosedRows;
}

/** The streams' names, as the log and a refusal spell them. */
export type RosterStreamName = "workspaces" | "merge_queue" | "recently_merged" | "closed";

/** The streams in the wire's order. */
export const ROSTER_STREAMS: readonly RosterStreamName[] = ["workspaces", "merge_queue", "recently_merged", "closed"];

/** One subscription's copy of the streams. */
export interface RosterIntake {
  /**
   * Apply PUSH over the copy held, and answer every stream as of PUSH, its
   * workspaces tree joined with every row whole. A whole push breaking its
   * contract, or a change naming a row no node holds, is refused
   * (`MalformedView`) and changes nothing. A change whose base is not the
   * revision held throws a `RosterGap` and changes nothing.
   */
  apply(push: RosterPush): RosterStreams;
  /** The run ended: the next push is a baseline again. */
  reset(): void;
  /** The streams as of the last push applied, or null before the run's first. */
  latest(): RosterStreams | null;
}

/** The streams PUSH carries, by name. */
export function carriedStreams(push: RosterPush): RosterStreamName[] {
  const carried: RosterStreamName[] = [];
  if (push.workspaces !== undefined) carried.push("workspaces");
  if (push.mergeQueue !== undefined) carried.push("merge_queue");
  if (push.recentlyMerged !== undefined) carried.push("recently_merged");
  if (push.closed !== undefined) carried.push("closed");
  return carried;
}

/**
 * The streams of A that are not the very snapshots B holds: the ones a push
 * replaced between the two. Snapshots are replaced whole, never patched, so
 * an unchanged stream is the same object.
 */
export function changedStreams(a: RosterStreams | null, b: RosterStreams): RosterStreamName[] {
  if (a === null) return [...ROSTER_STREAMS];
  const changed: RosterStreamName[] = [];
  if (a.workspaces !== b.workspaces) changed.push("workspaces");
  if (a.mergeQueue !== b.mergeQueue) changed.push("merge_queue");
  if (a.recentlyMerged !== b.recentlyMerged) changed.push("recently_merged");
  if (a.closed !== b.closed) changed.push("closed");
  return changed;
}

/** The path a push is refused at. */
const PUSH_PATH = "WatchWorkspaceRosterResponse.streams";

/**
 * A change that cannot be applied to the roster held: its base revision is
 * not the revision held, or nothing is held. The caller opens the stream
 * again; the first push of the new subscription is whole.
 */
export class RosterGap extends Error {
  constructor(
    /** The revision of the change. */
    readonly revision: bigint,
    /** The revision the change applies to. */
    readonly base: bigint,
    /** The revision held, or null when nothing is. */
    readonly held: bigint | null,
  ) {
    super(
      `the roster change at revision ${revision} applies to revision ${base}, and the roster held is ${
        held === null ? "nothing" : `revision ${held}`
      }`,
    );
    this.name = "RosterGap";
  }
}

/** The workspace id a row (tree node or content) is keyed by. */
export function rowKey(row: RosterRow | undefined, path: string): string {
  const id = row?.workspace?.workspace?.id;
  if (id === undefined || id === "") throw new MalformedView(path, "a roster row names no workspace");
  return id;
}

/** ITEMS with each element replaced by what F answers; the very array when none changed. */
function mapAll<T>(items: T[], f: (item: T) => T): T[] {
  let out: T[] | null = null;
  items.forEach((item, at) => {
    const next = f(item);
    if (next !== item && out === null) out = items.slice(0, at);
    if (out !== null) out.push(next);
  });
  return out ?? items;
}

export type RowMap = (row: RosterRow | undefined) => RosterRow | undefined;

function mapOpenRow(node: RosterOpenRow, f: RowMap): RosterOpenRow {
  const row = f(node.row);
  const children = mapAll(node.children, (child) => mapOpenRow(child, f));
  const repositoryBlocks = mapAll(node.repositoryBlocks, (block) => {
    const rows = mapAll(block.rows, (child) => mapOpenRow(child, f));
    return rows === block.rows ? block : { ...block, rows };
  });
  if (row === node.row && children === node.children && repositoryBlocks === node.repositoryBlocks) return node;
  return { ...node, row, children, repositoryBlocks };
}

function mapBacklogRow(node: RosterBacklogRow, f: RowMap): RosterBacklogRow {
  const row = f(node.row);
  const children = mapAll(node.children, (child) => mapBacklogRow(child, f));
  if (row === node.row && children === node.children) return node;
  return { ...node, row, children };
}

/**
 * TREE with every open and backlogged node's row replaced by what F answers
 * for it, in the tree's walk order. Only the messages on the path to a
 * replaced row are copied; the tree itself when none is.
 */
export function mapTreeRows(tree: WorkspaceRoster, f: RowMap): WorkspaceRoster {
  const repository = tree.repository;
  const sections =
    repository === undefined
      ? undefined
      : mapAll(repository.sections, (section) => {
          const entries = mapAll(section.entries, (entry) => {
            switch (entry.entry.case) {
              case "row": {
                const row = mapOpenRow(entry.entry.value, f);
                return row === entry.entry.value ? entry : { ...entry, entry: { case: "row" as const, value: row } };
              }
              case "subsection": {
                const sub = entry.entry.value;
                const rows = mapAll(sub.openRows?.rows ?? [], (node) => mapOpenRow(node, f));
                if (sub.openRows === undefined || rows === sub.openRows.rows) return entry;
                return {
                  ...entry,
                  entry: { case: "subsection" as const, value: { ...sub, openRows: { ...sub.openRows, rows } } },
                };
              }
              default:
                return entry;
            }
          });
          return entries === section.entries ? section : { ...section, entries };
        });
  const backlogRows = tree.backlog?.backlogRows;
  const backlogNodes = backlogRows === undefined ? undefined : mapAll(backlogRows.rows, (node) => mapBacklogRow(node, f));
  const repositoryChanged = repository !== undefined && sections !== repository.sections;
  const backlogChanged = backlogRows !== undefined && backlogNodes !== backlogRows.rows;
  if (!repositoryChanged && !backlogChanged) return tree;
  return {
    ...tree,
    ...(repositoryChanged ? { repository: { ...repository, sections } } : {}),
    ...(backlogChanged && tree.backlog !== undefined
      ? { backlog: { ...tree.backlog, backlogRows: { ...backlogRows, rows: backlogNodes } } }
      : {}),
  } as WorkspaceRoster;
}

/** Every open and backlogged row of TREE, by workspace id. */
function rowsOf(tree: WorkspaceRoster): Map<string, RosterRow> {
  const rows = new Map<string, RosterRow>();
  mapTreeRows(tree, (row) => {
    if (row !== undefined) rows.set(rowKey(row, "WorkspaceRoster"), row);
    return row;
  });
  return rows;
}

/** TREE joined with the whole row of every node's identity: CARRIED first, then HELD. */
function joinTree(
  tree: WorkspaceRoster,
  carried: ReadonlyMap<string, RosterRow>,
  held: ReadonlyMap<string, RosterRow>,
  revision: bigint,
): WorkspaceRoster {
  const missing: string[] = [];
  const listed = new Set<string>();
  const joined = mapTreeRows(tree, (node) => {
    const id = rowKey(node, `${PUSH_PATH}.workspaces`);
    listed.add(id);
    const content = carried.get(id) ?? held.get(id);
    if (content === undefined) {
      missing.push(id);
      return node;
    }
    return content;
  });
  if (missing.length > 0) {
    throw new MalformedView(
      `${PUSH_PATH}.workspaces`,
      `revision ${revision} lists ${missing.length} workspaces whose row content no push carried: ${missing.join(", ")}`,
    );
  }
  for (const id of carried.keys()) {
    if (!listed.has(id)) {
      throw new MalformedView(`${PUSH_PATH}.rows`, `revision ${revision} carries a row for workspace ${id}, which its tree does not list`);
    }
  }
  return joined;
}

/** A fresh copy of the roster's streams, for one subscription. */
export function createRosterIntake(): RosterIntake {
  let held: RosterStreams | null = null;
  let heldRows: ReadonlyMap<string, RosterRow> = new Map();
  return {
    apply(push: RosterPush): RosterStreams {
      const basis = requireCase(push.basis, `${PUSH_PATH}.basis`);
      const arm: string = basis.case;
      const carried = new Map<string, RosterRow>();
      for (const row of push.rows) carried.set(rowKey(row, `${PUSH_PATH}.rows`), row);
      let next: RosterStreams;
      if (basis.case === "whole") {
        const carriedStreamNames = carriedStreams(push);
        const missing = ROSTER_STREAMS.filter((name) => !carriedStreamNames.includes(name));
        if (missing.length > 0) {
          // REFUSED WHOLE: the stream pipeline logs and files the refusal
          // (`rpc.stream-frame-undecodable`), with this path and detail.
          throw new MalformedView(
            PUSH_PATH,
            `a whole push carries every stream; revision ${push.revision} lacks ${missing.join(", ")}`,
          );
        }
        next = {
          revision: push.revision,
          workspaces: joinTree(requireMessage(push.workspaces, `${PUSH_PATH}.workspaces`), carried, new Map(), push.revision),
          mergeQueue: requireMessage(push.mergeQueue, `${PUSH_PATH}.merge_queue`),
          recentlyMerged: requireMessage(push.recentlyMerged, `${PUSH_PATH}.recently_merged`),
          closed: requireMessage(push.closed, `${PUSH_PATH}.closed`),
        };
      } else if (basis.case === "change") {
        const base = (basis.value as { baseRevision: bigint }).baseRevision;
        if (held === null || held.revision !== base) {
          throw new RosterGap(push.revision, base, held === null ? null : held.revision);
        }
        const tree = push.workspaces ?? held.workspaces;
        next = {
          revision: push.revision,
          workspaces: joinTree(tree, carried, heldRows, push.revision),
          mergeQueue: push.mergeQueue ?? held.mergeQueue,
          recentlyMerged: push.recentlyMerged ?? held.recentlyMerged,
          closed: push.closed ?? held.closed,
        };
      } else {
        return unreachablePushArm(`${PUSH_PATH}.basis`, arm);
      }
      log.debug("applied a roster push", {
        operation: "sidebar.roster-push",
        context: {
          revision: String(push.revision),
          basis: arm,
          carried: carriedStreams(push),
          rows: push.rows.length,
        },
      });
      held = next;
      heldRows = rowsOf(next.workspaces);
      return next;
    },
    reset(): void {
      held = null;
      heldRows = new Map();
    },
    latest: () => held,
  };
}

/**
 * Apply PUSH through INTAKE, answering the streams as of it, or null when it
 * was a gap: the failure is recorded at ERROR and REOPEN is called to open the
 * stream again, whose first push is whole. Every other refusal is the caller's
 * (`MalformedView`).
 */
export function applyOrReopen(intake: RosterIntake, push: RosterPush, reopen: () => void): RosterStreams | null {
  try {
    return intake.apply(push);
  } catch (err) {
    if (!(err instanceof RosterGap)) throw err;
    log.error("a roster change could not be applied to the roster held; opening the stream again: {detail}", {
      operation: "sidebar.roster-gap",
      context: {
        revision: String(err.revision),
        base_revision: String(err.base),
        held_revision: err.held === null ? "nothing" : String(err.held),
      },
    }, { detail: err.message });
    reopen();
    return null;
  }
}

/**
 * The roster push a stream RESPONSE carries. A top-level arm this build has
 * no case for is forward-compat skew (`unreachablePushArm`); `ending` is the
 * stream pipeline's to consume and never reaches here.
 */
export function rosterPushOf(response: WatchWorkspaceRosterResponse): RosterPush {
  const push = requireCase(response.push, "WatchWorkspaceRosterResponse.push");
  if (push.case !== "streams") return unreachablePushArm("WatchWorkspaceRosterResponse.push", push.case);
  return requireMessage(push.value, PUSH_PATH);
}
