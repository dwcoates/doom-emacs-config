/**
 * The roster as the daemon sends it: a joined roster (every row whole inside
 * its tree, the shape every client holds) cut into a wire push whose tree
 * carries identities alone and whose `rows` carry the content
 * (frontend.v1.RosterPush). Not a test file: the one cut every fixture and
 * fake daemon shares, the inverse of `joinTree` in src/sidebar/roster-streams.ts.
 */
import { create } from "@bufbuild/protobuf";
import {
  RosterPushChangeSchema,
  RosterPushSchema,
  RosterPushWholeSchema,
  RosterRowSchema,
  type RosterClosedRows,
  type RosterMergedSection,
  type RosterMergeQueueSection,
  type RosterPush,
  type RosterRow,
  type WorkspaceRoster,
} from "../../proto/gen/ts/frontend/v1/sidebar_pb";
import { mapTreeRows } from "../src/sidebar/roster-streams.js";

/** The streams a wire push may carry, as joined messages; a missing one is left out of the push. */
export interface JoinedPush {
  revision: bigint;
  workspaces?: WorkspaceRoster;
  mergeQueue?: RosterMergeQueueSection;
  recentlyMerged?: RosterMergedSection;
  closed?: RosterClosedRows;
}

/**
 * The wire push carrying PARTS: its tree cut to identities and every row's
 * content in `rows` when it carries the workspaces stream, and the basis
 * stated: whole, or a change to BASE.
 */
export function wirePush(parts: JoinedPush, base?: bigint): RosterPush {
  const rows: RosterRow[] = [];
  const tree =
    parts.workspaces === undefined
      ? undefined
      : mapTreeRows(parts.workspaces, (node) => {
          if (node === undefined) return node;
          rows.push(node);
          return create(RosterRowSchema, { workspace: node.workspace });
        });
  return create(RosterPushSchema, {
    revision: parts.revision,
    ...(tree !== undefined ? { workspaces: tree, rows } : {}),
    ...(parts.mergeQueue !== undefined ? { mergeQueue: parts.mergeQueue } : {}),
    ...(parts.recentlyMerged !== undefined ? { recentlyMerged: parts.recentlyMerged } : {}),
    ...(parts.closed !== undefined ? { closed: parts.closed } : {}),
    basis:
      base === undefined
        ? { case: "whole", value: create(RosterPushWholeSchema, {}) }
        : { case: "change", value: create(RosterPushChangeSchema, { baseRevision: base }) },
  });
}

/** The whole wire push of a joined PUSH: what a subscription's first frame carries. */
export function wholeWire(joined: RosterPush): RosterPush {
  return wirePush({
    revision: joined.revision,
    workspaces: joined.workspaces,
    mergeQueue: joined.mergeQueue,
    recentlyMerged: joined.recentlyMerged,
    closed: joined.closed,
  });
}
