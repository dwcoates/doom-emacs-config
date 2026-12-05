/**
 * The rail's test harness: an AppContext over a scripted daemon, a fake
 * ticker, and roster fixtures built with `create` from the generated code.
 *
 * Not a test file — the shared arrangement every sidebar suite reuses, so no
 * suite builds its own idea of what a roster looks like.
 */
import { createDeploysFold, type DeploysFold } from "../../src/sidebar/deploys-fold.js";
import type { MergedGroupPages, MergedPages } from "../../src/sidebar/context.js";
import { MERGED_PAGE_SIZE } from "../../src/sidebar/merged-pages.js";
import type { RosterStreamName, RosterStreams } from "../../src/sidebar/roster-streams.js";
import { wirePush } from "../roster-wire.js";
import { clone, create, type MessageInitShape } from "@bufbuild/protobuf";
import { createRouterTransport, type ServiceImpl } from "@connectrpc/connect";
import { AgentRepl } from "../../../proto/gen/ts/agentrepl/v1/service_pb";
import { UpdateSidebarViewResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import { WatchWorkspaceRosterResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_workspace_roster_pb";
import {
  ListMergedWorkspacesResponseSchema,
  type ListMergedWorkspacesResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_list_merged_workspaces_pb";
import {
  RosterRowSchema,
  RosterRowDetailSchema,
  RosterRowWhenSchema,
  RosterBacklogSectionSchema,
  RosterOpenSectionSchema,
  RosterMergedRepoGroupSchema,
  RosterMergedRowSchema,
  RosterMergedSectionSchema,
  RosterMergeQueueRepoGroupSchema,
  RosterMergeQueueSectionSchema,
  RosterClosedRowsSchema,
  RosterMergeQueueActiveClockSchema,
  RosterMergeQueueHeadClockSchema,
  RosterMergeQueueHeadSchema,
  RosterMergeQueueSubjectSchema,
  RosterMergeQueueWaitingClockSchema,
  RosterMergeQueueWaitingSchema,
  RosterMergeQueueFixingTestsSchema,
  RosterMergeQueueResolvingConflictsSchema,
  RosterMergeQueueAwaitingFixingTestsSchema,
  RosterRepoMergeQueueSchema,
  WorkspaceRosterSchema,
  type RosterBacklogSection,
  type RosterMergeQueueHead,
  type RosterMergeQueueHeadClock,
  type RosterMergeQueueSubject,
  type RosterMergeQueueWaiting,
  type RosterOpenSection,
  type RosterMergedRepoGroup,
  type RosterMergedRow,
  type RosterMergedSection,
  type RosterPush,
  type RosterMergeQueueRepoGroup,
  type RosterMergeQueueSection,
  type RosterOpenRow,
  RosterRepoDivergenceSchema,
  type RosterRow,
  type WorkspaceRoster,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import {
  backlogRow,
  numberTabs,
  openRow,
  sectionMenu,
  spaceRow,
  withFamily,
  withRepositoryBlocks,
  type TestShownSection,
  type TestRepositoryBlock,
  type TestSpaceKind,
} from "../roster-families.js";

export { backlogRow, openRow, spaceRow };
import type { Ticker } from "../../src/clock.js";
import { createDrawnStatusLog } from "../../src/drawn-status.js";
import type { FailureSink } from "../../src/failure/sink.js";
import { createAgentReplClient } from "../../src/rpc/client.js";
import { type AppContext } from "../../src/rpc/context.js";
import { testAppContext } from "../rpc/app-context.js";
import { AttentionRegistry } from "../../src/sidebar/attention.js";
import type { Timers } from "../../src/timers.js";
import type { RailContext, SidebarContext } from "../../src/sidebar/context.js";
import { createSidebarView, type DrawnView, type SidebarView } from "../../src/sidebar/view.js";
import { createDropdowns } from "../../src/sidebar/dropdowns.js";
import { createRowHover } from "../../src/sidebar/row-hover.js";
import { createRowMenus } from "../../src/sidebar/row-menu.js";
import { createArrangeHold } from "../../src/sidebar/arrange.js";
import { createSelectionFade } from "../../src/sidebar/selection-fade.js";
import { createFoldFade } from "../../src/sidebar/fold-fade.js";
import { createMidDeploy } from "../../src/sidebar/mid-deploy.js";
import { rosterApps, type TestThread } from "../roster-apps.js";
import type { PriorityArm } from "../../src/name-prefix.js";

/** The webview's own workspace. */
export const WORKSPACE = create(WorkspaceRefSchema, { id: "ws-self", dir: "/w/self" });

/** A fixed "now", so every age in a fixture is exact. */
export const NOW = 1_700_000_000_000;

/**
 * Local midnight at the start of NOW's day, and of the day after: a merge
 * case pinned to either sits on a known side of a date line whatever zone
 * the suite runs in.
 */
export function startOfToday(): number {
  const midnight = new Date(NOW);
  midnight.setHours(0, 0, 0, 0);
  return midnight.getTime();
}
export function startOfTomorrow(): number {
  const midnight = new Date(startOfToday());
  midnight.setDate(midnight.getDate() + 1);
  return midnight.getTime();
}

/** A sink that swallows: no sidebar test asserts on client-local failures. */
export const SINK: FailureSink = { report: () => undefined, retract: () => undefined };

/** A ticker under the test's control, with the subscriber count exposed. */
export function fakeTicker(now: number = NOW): Ticker & {
  tick(at: number): void;
  subscribers(): number;
} {
  const listeners = new Set<(nowMs: number) => void>();
  return {
    now: () => now,
    subscribe(fn) {
      listeners.add(fn);
      return () => listeners.delete(fn);
    },
    tick(at: number): void {
      for (const fn of [...listeners]) fn(at);
    },
    subscribers: () => listeners.size,
  };
}

/**
 * Give EL a scroll offset that clamps between 0 and MAX, as the engine
 * clamps it: jsdom keeps no scroll offset of its own.
 */
export function scrollable<T extends HTMLElement>(el: T, max = 1000): T {
  let top = 0;
  Object.defineProperty(el, "scrollTop", {
    configurable: true,
    get: () => top,
    set: (v: number) => {
      top = Math.max(0, Math.min(v, max));
    },
  });
  return el;
}

/** Timers a suite advances by hand, for the blink cadence. */
export function fakeTimers(): Timers & { run(): boolean } {
  let next = 1;
  const pending = new Map<number, () => void>();
  return {
    setTimeout(fn) {
      const handle = next++;
      pending.set(handle, fn);
      return handle;
    },
    clearTimeout(handle) {
      pending.delete(handle);
    },
    /** Fire every timer armed right now. Answers whether any was. */
    run(): boolean {
      const due = [...pending.entries()];
      pending.clear();
      for (const [, fn] of due) fn();
      return due.length > 0;
    },
  };
}

/**
 * An AppContext whose daemon is IMPL. UpdateSidebarView answers success unless
 * IMPL says otherwise: every hover and fold asks it, so a suite about
 * something else need not script it.
 */
export function appContext(impl: Partial<ServiceImpl<typeof AgentRepl>> = {}, ticker?: Ticker): AppContext {
  const transport = createRouterTransport(({ service }) => {
    service(AgentRepl, {
      updateSidebarView: () => create(UpdateSidebarViewResponseSchema, { result: { case: "success", value: {} } }),
      ...impl,
    });
  });
  return testAppContext({
    client: createAgentReplClient(transport),
    workspace: WORKSPACE,
    ticker: ticker ?? fakeTicker(),
    failures: SINK,
    composerEnabled: false,
  });
}

/**
 * A context over CTX, with a fresh view and no ask in flight, that serves both
 * as a rail's (`RailContext`, what the roster drawer takes) and as one drawn
 * section's (`SidebarContext`, what a section or row draws through). As the
 * latter, its copies of the view are one scope's and its teardowns are kept
 * in `disposers` for the test to read.
 */
export function sidebarContext(
  ctx: AppContext = appContext(),
  timers: Timers = fakeTimers(),
  view: SidebarView = createSidebarView(),
  openDetails: Set<string> = new Set(),
  deploysFold: DeploysFold = createDeploysFold(document, () => undefined),
  mergedPages: MergedPages = allMergesLoaded(),
): SidebarContext & RailContext & { view: DrawnView & SidebarView; attention: AttentionRegistry; disposers: Array<() => void> } {
  const disposers: Array<() => void> = [];
  const dropdowns = createDropdowns();
  const own = view.scope();
  return {
    ctx,
    view: {
      track: (key, wire, paint) => own.track(key, wire, paint),
      ask: (key, value) => view.ask(key, value),
      abandon: (key, token) => view.abandon(key, token),
      scope: () => view.scope(),
    },
    openDetails,
    drawnStatus: createDrawnStatusLog("sidebar row", "sidebar.drawn-status"),
    dropdowns,
    rowHover: createRowHover(dropdowns, openDetails),
    rowMenus: createRowMenus(dropdowns),
    attention: new AttentionRegistry(timers),
    selectionFade: createSelectionFade(document),
    foldFade: createFoldFade(document),
    shownAhead: () => null,
    arrange: {
      hold: createArrangeHold(() => undefined),
      layer: document.createElement("div"),
      status: document.createElement("div"),
    },
    deploysFold,
    mergedPages,
    midDeploy: createMidDeploy(),
    disposers,
    onDispose: (fn) => {
      disposers.push(fn);
    },
  };
}

/**
 * The push carrying STREAMS' snapshots: every stream unless ONLY names which,
 * at STREAMS' revision.
 */
export function pushOf(streams: RosterStreams, only?: readonly RosterStreamName[], base?: bigint): RosterPush {
  const carries = (name: RosterStreamName): boolean => only === undefined || only.includes(name);
  return wirePush(
    {
      revision: streams.revision,
      ...(carries("workspaces") ? { workspaces: streams.workspaces } : {}),
      ...(carries("merge_queue") ? { mergeQueue: streams.mergeQueue } : {}),
      ...(carries("recently_merged") ? { recentlyMerged: streams.recentlyMerged } : {}),
      ...(carries("closed") ? { closed: streams.closed } : {}),
    },
    only === undefined && base === undefined ? undefined : (base ?? streams.revision - 1n),
  );
}

/**
 * A response stream that yields PUSHES (a `RosterStreams` is the push
 * carrying every stream of it) and then never concludes.
 */
export function rosterStream(
  pushes: ReadonlyArray<RosterStreams | RosterPush>,
): Partial<ServiceImpl<typeof AgentRepl>> {
  return {
    watchWorkspaceRoster: async function* () {
      for (const push of pushes) {
        const value = "$typeName" in push ? push : pushOf(push);
        yield create(WatchWorkspaceRosterResponseSchema, { push: { case: "streams", value } });
      }
      // A standing stream never ends on its own.
      await new Promise<never>(() => undefined);
    },
  };
}

/** A minimal row: a workspace, a name, a status, and the required boxes. */
export function row(init: {
  id: string;
  name?: string;
  /** The emoji-ack glyph the name's prefix wears; omitted = none. */
  glyph?: string;
  dir?: string;
  status?: MessageInitShape<typeof RosterRowSchema>["status"];
  current?: boolean;
  closed?: boolean;
  attention?: boolean;
  /** The VIEWED marker: present means the daemon holds this row PARTIAL. */
  viewed?: boolean;
  /** The UNREAD-TURN-END marker's turn end; omitted = no marker. */
  idleAsyncUnread?: MessageInitShape<typeof RosterRowSchema>["idleAsyncUnread"];
  /** The REVIVING marker: present while the daemon revives this workspace. */
  reviving?: boolean;
  /** The ONE-SHOT mark's outcome; omitted = the workspace is no one-shot. */
  oneShot?: boolean;
  opening?: boolean;
  /** The ASYNC-MERGING marker: present while the workspace's own branch merges async. */
  asyncMerging?: boolean;
  /** The MERGE-PAUSED marker: present while the queue holding the row's merge is paused. */
  mergePaused?: boolean;
  mergeTurn?: boolean;
  /** The OPEN-OWNED-PULL-REQUEST marker: present while the workspace owns a pull request still open. */
  openOwnedPullRequest?: boolean;
  /** The context-heat marker's window fill; absent draws no marker. */
  contextHeat?: number;
  /** The durable last-selected instant, epoch ms; omitted = never selected. */
  lastSelectedAtMs?: bigint;
  /** The priority icon the name's prefix wears; omitted = unprioritized. */
  priority?: PriorityArm;
  /** The when-column's ARM; omitted = no turn running, as a live row with no turn draws. */
  when?: MessageInitShape<typeof RosterRowWhenSchema>["shown"];
  detail?: MessageInitShape<typeof RosterRowDetailSchema>;
  /** What a click on the row does (frontend.v1.RosterRowClick); omitted = it selects, as an open row's does. */
  click?: MessageInitShape<typeof RosterRowSchema>["click"];
  children?: RosterRow[];
}): RosterRow {
  const built = create(RosterRowSchema, {
    workspace: { workspace: { id: init.id, dir: init.dir ?? `/w/${init.id}` } },
    name: {
      text: init.name ?? init.id,
      ...(init.priority === undefined && init.glyph === undefined
        ? {}
        : {
            prefix: {
              ...(init.priority === undefined ? {} : { priority: { level: { case: init.priority, value: {} } } }),
              ...(init.glyph === undefined ? {} : { emojiAck: { text: init.glyph } }),
            },
          }),
    },
    status: init.status ?? { case: "ready", value: {} },
    current: { current: init.current ?? false },
    closed: { closed: init.closed ?? false },
    when: { shown: init.when ?? { case: "noTurnRunning", value: {} } },
    detail: init.detail ?? {},
    click: init.click ?? { click: { case: "select", value: {} } },
    ...(init.attention === true ? { attention: {} } : {}),
    ...(init.viewed === true ? { viewed: {} } : {}),
    ...(init.idleAsyncUnread === undefined ? {} : { idleAsyncUnread: init.idleAsyncUnread }),
    ...(init.reviving === true ? { reviving: {} } : {}),
    ...(init.oneShot === true ? { oneShot: {} } : {}),
    ...(init.opening === true ? { opening: {} } : {}),
    ...(init.asyncMerging === true ? { asyncMerging: {} } : {}),
    ...(init.mergePaused === true ? { mergePaused: {} } : {}),
    ...(init.mergeTurn === true ? { mergeTurn: {} } : {}),
    ...(init.openOwnedPullRequest === true ? { openOwnedPullRequest: {} } : {}),
    ...(init.contextHeat !== undefined ? { contextHeat: { windowFill: init.contextHeat } } : {}),
    ...(init.lastSelectedAtMs === undefined ? {} : { lastSelected: { atMs: init.lastSelectedAtMs } }),
  });
  return withFamily(built, init.children ?? []);
}

/** The workspace id of the lead of repository ID's space, as `repoSection` makes it unless told. */
export function repoLeadId(id: string): string {
  return `lead-${id}`;
}

/** One subsection-kind space of a test repository: its lead's id is the subsection's key. */
export interface TestSubsection {
  id: string;
  label?: string;
  rows?: RosterRow[];
  /** The space's kind; a subsection the user made unless said. */
  kind?: "subsection" | "oneShots" | "mergeQueue";
  collapsed?: boolean;
  /** Its lead is the selection; not unless said. */
  current?: boolean;
  /** Its lead takes a tab; untabbed unless said. */
  tabbed?: boolean;
  /** Its header stands just before the row BEFORE names; after every row unless said. */
  before?: string;
  /** The daemon's fold indicator: how many workspaces the fold hides; none unless said. */
  foldHides?: number;
}

/** The space kind a test subsection's KIND and ID make. */
function subsectionKind(kind: TestSubsection["kind"], id: string): TestSpaceKind {
  switch (kind ?? "subsection") {
    case "subsection":
      return { case: "subsection", value: { key: { subsectionId: id } } };
    case "oneShots":
      return { case: "oneShots", value: { key: { subsectionId: id } } };
    case "mergeQueue":
      return { case: "mergeQueue", value: {} };
  }
}

/**
 * One repository's space: its lead's open row, drawn as the repository's
 * header (frontend.v1.RosterOpenRow.space), its members its children: ROWS,
 * each a workspace's row with its family, and SUBSECTIONS, each a
 * subsection-kind space's header over its own rows, standing where BEFORE
 * says. The lead is `repoLeadId(id)` unless said, and takes no tab.
 */
export function repoSection(init: {
  id: string;
  label?: string;
  rows?: RosterRow[];
  /** The daemon-held fold; expanded unless said. */
  collapsed?: boolean;
  /** The label hover's measurement; pending unless said. */
  divergence?: MessageInitShape<typeof RosterRepoDivergenceSchema>;
  /** The repository's lead: its workspace id, whether it is the selection, whether it takes a tab. */
  lead?: { id?: string; current?: boolean; tabbed?: boolean };
  /** The lead's workspaces of other repositories, drawn after its members. */
  blocks?: readonly TestRepositoryBlock[];
  /** The repository's subsection-kind spaces, in order; none unless said. */
  subsections?: TestSubsection[];
  /** The daemon's fold indicator: how many workspaces the fold hides; none unless said. */
  foldHides?: number;
}): RosterOpenRow {
  const members = (init.rows ?? []).map(openRow);
  for (const sub of init.subsections ?? []) {
    const header = spaceRow(
      row({ id: sub.id, current: sub.current }),
      {
        name: sub.label ?? sub.id,
        kind: subsectionKind(sub.kind, sub.id),
        collapsed: sub.collapsed,
        foldHides: sub.foldHides,
        tabbed: sub.tabbed,
      },
      (sub.rows ?? []).map(openRow),
    );
    const at = sub.before === undefined ? -1 : members.findIndex((m) => m.space === undefined && m.row?.workspace?.workspace?.id === sub.before);
    if (sub.before !== undefined && at < 0) throw new Error(`harness: no row ${sub.before} for subsection ${sub.id} to stand before`);
    members.splice(at < 0 ? members.length : at, 0, header);
  }
  const lead = spaceRow(
    row({ id: init.lead?.id ?? repoLeadId(init.id), current: init.lead?.current }),
    {
      name: init.label ?? init.id,
      kind: {
        case: "repository",
        value: {
          key: { repository: { id: init.id, dir: `/repo/${init.id}` } },
          divergence: init.divergence ?? { state: { case: "pending", value: {} } },
        },
      },
      collapsed: init.collapsed,
      foldHides: init.foldHides,
      tabbed: init.lead?.tabbed,
    },
    members,
  );
  return init.blocks === undefined ? lead : withRepositoryBlocks(lead, init.blocks);
}

/** Every workspace row (no space's header) of the repository spaces SPACES, at every depth. */
function memberRows(spaces: readonly RosterOpenRow[]): RosterOpenRow[] {
  const out: RosterOpenRow[] = [];
  const visit = (open: RosterOpenRow): void => {
    if (open.space === undefined) out.push(open);
    open.children.forEach(visit);
    for (const block of open.repositoryBlocks) block.rows.forEach(visit);
  };
  spaces.forEach(visit);
  return out;
}

/**
 * The Recently Merged section with one group holding ROWS, or none. Its
 * daemon-held fold is COLLAPSED unless said, as the rail leaves it once the
 * focus has left the page.
 */
export function mergedSection(rows: RosterRow[] = [], collapsed: boolean = true, sized: number | null = null): RosterMergedSection {
  return mergedBand(rows.length === 0 ? [] : [mergedGroup({ id: "repo-1", rows })], collapsed, sized);
}

/**
 * A band section's height arm: SIZED lines, or FITTED (null) as the daemon
 * draws a section nobody has sized.
 */
export function bandHeight(sized: number | null): { case: "fitted"; value: object } | { case: "sized"; value: { lines: number } } {
  return sized === null ? { case: "fitted", value: {} } : { case: "sized", value: { lines: sized } };
}

/**
 * The Recently Merged section carrying GROUPS' summaries, its fold and its
 * height (`bandHeight`) stated, and its set of merged workspaces named TOKEN
 * (1 unless said). Its header counts every group's merges, as the daemon
 * draws it.
 */
export function mergedBand(
  groups: RosterMergedRepoGroup[],
  collapsed: boolean = true,
  sized: number | null = null,
  token: bigint = 1n,
): RosterMergedSection {
  return create(RosterMergedSectionSchema, {
    header: {
      label: { text: "Recently Merged" },
      count: { workspaces: groups.reduce((sum, group) => sum + (group.summary?.count?.merges ?? 0), 0) },
    },
    groups,
    mergedRevision: { revision: token },
    fold: collapsed ? { case: "collapsed", value: {} } : { case: "expanded", value: {} },
    height: bandHeight(sized),
  });
}

/** The merged rows each harness group was built from: what its pages hold. */
const MERGED_ROWS = new WeakMap<RosterMergedRepoGroup, RosterMergedRow[]>();

/** The merged rows GROUP (a `mergedGroup`) was built from, most recent first. */
export function mergedRowsOf(group: RosterMergedRepoGroup): RosterMergedRow[] {
  return MERGED_ROWS.get(group) ?? [];
}

/** ROWS as pages of ten, as ListMergedWorkspaces answers them. */
export function pagesOfTen<T>(rows: readonly T[]): T[][] {
  const pages: T[][] = [];
  for (let i = 0; i < rows.length; i += MERGED_PAGE_SIZE) pages.push(rows.slice(i, i + MERGED_PAGE_SIZE));
  return pages;
}

/**
 * Merged pages where every merge of every harness group (`mergedGroup`) is
 * loaded and every page agrees with its summary: what a drawer test draws
 * through, so it reads the drawing and not the loading (merged-pages.ts has
 * its own suite).
 */
export function allMergesLoaded(): MergedPages {
  return {
    agree: () => "draw",
    loaded: (group): MergedGroupPages => {
      const rows = mergedRowsOf(group);
      return { pages: pagesOfTen(rows), more: false, rows: rows.length };
    },
    version: () => 0,
    check: () => undefined,
    foldsChanged: () => undefined,
    dispose: () => undefined,
  };
}

/**
 * A daemon answering ListMergedWorkspaces from SECTIONS' harness groups
 * (`mergedGroup`): each group's rows ten at a time, at the token of the last
 * section listing it.
 */
export function listMergedFrom(sections: readonly RosterMergedSection[]): Partial<ServiceImpl<typeof AgentRepl>> {
  return {
    listMergedWorkspaces: (request) => {
      let found: { group: RosterMergedRepoGroup; token: bigint } | null = null;
      for (const section of sections) {
        const group = section.groups.find((g) => g.key?.repository?.id === request.repository?.id);
        if (group !== undefined) found = { group, token: section.mergedRevision?.revision ?? 0n };
      }
      if (found === null) {
        return create(ListMergedWorkspacesResponseSchema, {
          result: { case: "error", value: { cause: { case: "unknownRepository", value: { repository: request.repository } } } },
        });
      }
      return mergedPageAnswer(mergedRowsOf(found.group), request.page, found.token);
    },
  };
}

/** The answer for page PAGE of ROWS, at TOKEN: `more` while rows follow it, else `last`. */
export function mergedPageAnswer(rows: readonly RosterMergedRow[], page: number, token: bigint): ListMergedWorkspacesResponse {
  const slice = rows.slice(page * MERGED_PAGE_SIZE, (page + 1) * MERGED_PAGE_SIZE);
  const omitted = Math.max(0, rows.length - (page + 1) * MERGED_PAGE_SIZE);
  return create(ListMergedWorkspacesResponseSchema, {
    result: {
      case: "success",
      value: {
        revision: { revision: token },
        extent:
          omitted > 0
            ? { case: "more", value: { rows: { rows: slice }, omitted } }
            : { case: "last", value: { rows: { rows: slice } } },
      },
    },
  });
}

/** Merged pages where nothing is loaded: a folded band's, or one whose fetch failed. */
export function noMergesLoaded(): MergedPages {
  return { ...allMergesLoaded(), loaded: () => ({ pages: [], more: false, rows: 0 }) };
}

/**
 * The Merge Queue section carrying GROUPS, none unless said, and its fold
 * stated: EXPANDED unless said, as the daemon draws a section nobody has
 * folded. Its header's count is the web app's, summed over GROUPS' queues.
 */
export function mergeQueueBand(groups: RosterMergeQueueRepoGroup[] = [], collapsed: boolean = false, sized: number | null = null): RosterMergeQueueSection {
  return create(RosterMergeQueueSectionSchema, {
    header: { label: { text: "Merge Queue" } },
    groups,
    fold: collapsed ? { case: "collapsed", value: {} } : { case: "expanded", value: {} },
    height: bandHeight(sized),
  });
}

/** One repository's group inside the Merge Queue section: its QUEUE, an empty one unless said. */
export function queueGroup(init: {
  id: string;
  label?: string;
  queue?: MessageInitShape<typeof RosterRepoMergeQueueSchema>;
}): RosterMergeQueueRepoGroup {
  return create(RosterMergeQueueRepoGroupSchema, {
    key: { repository: { id: init.id, dir: `/r/${init.id}` } },
    header: { label: { text: init.label ?? init.id } },
    queue: create(RosterRepoMergeQueueSchema, init.queue ?? {}),
  });
}

/**
 * One repository's group inside the Recently Merged section, its summary
 * built from ROWS as the daemon builds it: their count (COUNT unless said),
 * the first's instant as the latest, and every one of them as a merge of the
 * last day (RECENT unless said), with its commits. A row left on `row`'s
 * default when arm (no turn running) is stamped on the merged arm, as the
 * daemon stamps every merged row, a minute apart and most recent first. The
 * rows are what its pages hold (`mergedRowsOf`).
 */
export function mergedGroup(init: {
  id: string;
  label?: string;
  rows?: RosterRow[];
  count?: number;
  latestMs?: number;
  recent?: Array<{ atMs: number; commits?: number }>;
}): RosterMergedRepoGroup {
  const rows = (init.rows ?? []).map((r, i) => {
    if (r.when === undefined || r.when.shown.case !== "noTurnRunning") return r;
    const stamped = clone(RosterRowSchema, r);
    stamped.when = create(RosterRowWhenSchema, { shown: { case: "merged", value: { atMs: BigInt(1_000_000_000 - i * 60_000) } } });
    return stamped;
  });
  const atMs = (r: RosterRow): number => (r.when?.shown.case === "merged" ? Number(r.when.shown.value.atMs) : 0);
  const recent =
    init.recent ??
    rows.map((r) => ({ atMs: atMs(r), ...(r.detail?.commits === undefined ? {} : { commits: r.detail.commits.count }) }));
  const group = create(RosterMergedRepoGroupSchema, {
    key: { repository: { id: init.id, dir: `/r/${init.id}` } },
    header: { label: { text: init.label ?? init.id } },
    summary: {
      count: { merges: init.count ?? rows.length },
      latest: { mergedAtMs: BigInt(init.latestMs ?? (rows.length === 0 ? 1_000_000_000 : Math.max(...rows.map(atMs)))) },
      recent: recent.map((merge) => ({ mergedAtMs: BigInt(merge.atMs), ...(merge.commits === undefined ? {} : { commits: merge.commits }) })),
    },
  });
  MERGED_ROWS.set(group, rows.map((row) => create(RosterMergedRowSchema, { row })));
  return group;
}

/**
 * The backlog. Its daemon-held fold is EXPANDED unless
 * said, as the daemon draws a section nobody has folded; its count is the
 * rows it carries unless said.
 */
export function backlogSection(
  rows: RosterRow[] = [],
  count: number = rows.length,
  collapsed: boolean = false,
  sized: number | null = null,
): RosterBacklogSection {
  return create(RosterBacklogSectionSchema, {
    header: { label: { text: "Backlog" }, count: { workspaces: count } },
    backlogRows: { rows: rows.map(backlogRow) },
    fold: collapsed ? { case: "collapsed", value: {} } : { case: "expanded", value: {} },
    height: bandHeight(sized),
  });
}

/**
 * The open-workspaces section. Its daemon-held fold is EXPANDED unless said,
 * as the daemon draws a section nobody has folded.
 */
export function openSection(collapsed: boolean = false): RosterOpenSection {
  return create(RosterOpenSectionSchema, {
    label: { text: "Open" },
    fold: collapsed ? { case: "collapsed", value: {} } : { case: "expanded", value: {} },
  });
}

/**
 * A whole roster, every stream of it as of one push (REVISION, 1 unless
 * said), with every required box present.
 */
export function roster(init: {
  revision?: bigint;
  repos?: RosterOpenRow[];
  merged?: RosterMergedSection;
  mergeQueue?: RosterMergeQueueSection;
  backlog?: RosterBacklogSection;
  open?: RosterOpenSection;
  /** The daemon-resolved open count; unless said, every workspace row the spaces hold. */
  openCount?: number;
  /** The daemon-resolved open count's unfolded rows; unless said, the count. */
  openUnfolded?: number;
  current?: string;
  /** The daemon-resolved agent-repl version; omitted = unset. */
  version?: string;
  /**
   * Which open rows have a numbered tab, first tab first: each listed DRAWN
   * row is numbered by its place among them, and every other open row is
   * folded. Unless said, every open row no collapsed fold covers is
   * numbered in the Open section's walk, as the daemon numbers it.
   */
  tabs?: Array<{ id: string; drawn?: "drawn" | "withheldCollapsed" }>;
  /** The Chat app is shown, with these threads (id and name). */
  chat?: TestThread[];
  /** The section the heading's menu shows; Open unless said. */
  shown?: TestShownSection;
} = {}): RosterStreams {
  const repos = init.repos ?? [];
  const counted = memberRows(repos).length;
  numberTabs(
    repos,
    init.tabs?.filter((tab) => (tab.drawn ?? "drawn") === "drawn").map((tab) => tab.id),
  );
  const workspaces: WorkspaceRoster = create(WorkspaceRosterSchema, {
    repository: { spaces: repos, openCount: { workspaces: init.openCount ?? counted, unfolded: init.openUnfolded ?? init.openCount ?? counted } },
    open: init.open ?? openSection(),
    sectionMenu: sectionMenu(init.shown),
    backlog: init.backlog ?? backlogSection(),
    ...rosterApps(init.chat),
    ...(init.current === undefined
      ? {}
      : { current: { workspace: { id: init.current, dir: `/w/${init.current}` } } }),
    ...(init.version === undefined ? {} : { version: { text: init.version } }),
  });
  return {
    revision: init.revision ?? 1n,
    workspaces,
    mergeQueue: init.mergeQueue ?? mergeQueueBand(),
    recentlyMerged: init.merged ?? mergedSection(),
    closed: create(RosterClosedRowsSchema, {}),
  };
}

export { primaryPointer, settleOwedDragClick } from "../drag-pointer.js";

/** The drawn entries of a repository space's list, in order: a row by its id, a subsection-kind space as [id], the merge queue's as <merge-queue>. */
export function drawnEntries(list: Element): string[] {
  return [...list.children].map((el) =>
    el.classList.contains("sb-subsection")
      ? el.getAttribute("data-space-kind") === "merge-queue"
        ? "<merge-queue>"
        : `[${el.getAttribute("data-subsection")}]`
      : (el.getAttribute("data-roster-row") ?? "?"),
  );
}

/**
 * A merge queue subject of workspace ID, named NAME (ID unless said),
 * revealing REVEAL when given.
 */
export function queueSubject(id: string, init: { name?: string; reveal?: string } = {}): RosterMergeQueueSubject {
  return create(RosterMergeQueueSubjectSchema, {
    workspace: { id, dir: `/w/${id}` },
    name: init.name ?? id,
    reveal: init.reveal === undefined ? undefined : { value: init.reveal },
  });
}

/** The clock of a merge active since SINCE_MS. */
export function activeClock(sinceMs: number) {
  return create(RosterMergeQueueActiveClockSchema, { activeSinceMs: BigInt(sinceMs) });
}

/** The clock of a merge waiting since SINCE_MS, having waited WAITED_MS before. */
export function waitingClock(sinceMs: number, waitedMs = 0) {
  return create(RosterMergeQueueWaitingClockSchema, { waitingSinceMs: BigInt(sinceMs), waitedBeforeMs: BigInt(waitedMs) });
}

/** The head's clock, active since SINCE_MS. */
export function activeHeadClock(sinceMs: number): RosterMergeQueueHeadClock {
  return create(RosterMergeQueueHeadClockSchema, { stretch: { case: "active", value: activeClock(sinceMs) } });
}

/** The head's clock, waiting since SINCE_MS, having waited WAITED_MS before. */
export function waitingHeadClock(sinceMs: number, waitedMs = 0): RosterMergeQueueHeadClock {
  return create(RosterMergeQueueHeadClockSchema, { stretch: { case: "waiting", value: waitingClock(sinceMs, waitedMs) } });
}

/** A merge queue head being worked on, credited to ID, with STAGES, on CLOCK (active since NOW by default). */
export function mergingHead(
  id: string,
  init: {
    stages?: MessageInitShape<typeof RosterMergeQueueHeadSchema>["stages"];
    subject?: RosterMergeQueueSubject;
    clock?: RosterMergeQueueHeadClock;
  } = {},
): RosterMergeQueueHead {
  return create(RosterMergeQueueHeadSchema, {
    subject: init.subject ?? queueSubject(id),
    stages: init.stages ?? [],
    clock: init.clock ?? activeHeadClock(NOW),
    standing: { case: "merging", value: {} },
  });
}

/** A merge queue head waiting to be admitted, credited to ID, on CLOCK (waiting since NOW by default). */
export function waitingHead(id: string, clock: RosterMergeQueueHeadClock = waitingHeadClock(NOW)): RosterMergeQueueHead {
  return create(RosterMergeQueueHeadSchema, { subject: queueSubject(id), clock, standing: { case: "waiting", value: {} } });
}

/** The merge holding the fixing-tests slot, active since SINCE. */
export function fixingTestsMerge(ws: string, since: number) {
  return create(RosterMergeQueueFixingTestsSchema, { subject: queueSubject(ws), clock: activeClock(since) });
}

/** A merge resolving its conflicts, active since SINCE. */
export function resolvingConflictsMerge(ws: string, since: number) {
  return create(RosterMergeQueueResolvingConflictsSchema, { subject: queueSubject(ws), clock: activeClock(since) });
}

/** A merge awaiting the fixing-tests slot, waiting since SINCE, having waited WAITED before. */
export function awaitingFixingTestsMerge(ws: string, since: number, waited = 0) {
  return create(RosterMergeQueueAwaitingFixingTestsSchema, { subject: queueSubject(ws), clock: waitingClock(since, waited) });
}

/** A merge waiting in line, credited to ID, on CLOCK (waiting since 0 by default). */
export function waitingMerge(
  id: string,
  init: { clock?: ReturnType<typeof waitingClock>; subject?: RosterMergeQueueSubject } = {},
): RosterMergeQueueWaiting {
  return create(RosterMergeQueueWaitingSchema, {
    subject: init.subject ?? queueSubject(id),
    clock: init.clock ?? waitingClock(0),
  });
}
