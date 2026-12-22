/**
 * The footer suites' shared fixtures: a scripted `AgentRepl` with a hand-fed
 * `WatchFooter` tail, a context wired to it, and builders for the view.
 *
 * NOT A SUITE — vitest collects only `*.test.ts`. It exists so every footer
 * suite scripts the same two verbs the same way, and so a `FooterView` fixture
 * is built once from the generated schemas rather than five times by hand.
 */
import { create, type MessageInitShape } from "@bufbuild/protobuf";
import { createRouterTransport } from "@connectrpc/connect";
import { AgentRepl } from "../../../proto/gen/ts/agentrepl/v1/service_pb";
import {
  FinishWorkspaceResponseSchema,
  type FinishWorkspaceRequest,
  type FinishWorkspaceResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_finish_workspace_pb";
import {
  InterruptResponseSchema,
  type InterruptRequest,
  type InterruptResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_interrupt_pb";
import {
  WatchFooterResponseSchema,
  type WatchFooterRequest,
  type WatchFooterResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_footer_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { FeedIdSchema, type FeedId } from "../../../proto/gen/ts/frontend/v1/feed_pb";
import {
  FooterAgentRowSchema,
  FooterCronRowSchema,
  FooterWakeupRowSchema,
  FooterExpandedSchema,
  FooterExpandedTokensSchema,
  FooterLiveWorkChipsSchema,
  FooterChildRowSchema,
  FooterMonitorRowSchema,
  FooterShellRowSchema,
  FooterStatusActivityUpdateSchema,
  FooterStatusIdleSchema,
  FooterSubStatusIdleReadySchema,
  FooterStripSchema,
  FooterTaskRowSchema,
  FooterTokensCellSchema,
  FooterViewSchema,
  type FooterExpanded,
  type FooterStatus,
  type FooterStrip,
  type FooterView,
} from "../../../proto/gen/ts/frontend/v1/footer_pb";
import type { FailureKind } from "../../../proto/gen/ts/frontend/v1/failure_pb";
import { createTicker } from "../../src/clock.js";
import type { ClientFailureArm, FailureSink } from "../../src/failure/sink.js";
import { createAgentReplClient } from "../../src/rpc/client.js";
import { type AppContext } from "../../src/rpc/context.js";
import { testAppContext } from "../rpc/app-context.js";
import { USAGE_BEARING_ARMS, usageActivity, usageLine } from "./usage-line.js";

export const WORKSPACE = create(WorkspaceRefSchema, { id: "ws-1", dir: "/w" });

/** Records every failure the footer reports, so a test can assert the arms. */
export class RecordingSink implements FailureSink {
  readonly reported: string[] = [];
  readonly retracted: ClientFailureArm[] = [];
  report(kind: FailureKind): void {
    this.reported.push(kind.kind.case ?? "unset");
  }
  retract(arm: ClientFailureArm): void {
    this.retracted.push(arm);
  }
}

/**
 * A stream the test feeds by hand.
 *
 * A generator that RETURNS would end the stream, which the standing-stream
 * machinery correctly treats as a transport failure and reopens; a channel
 * keeps it open for as long as the test needs it.
 */
export class Channel<T> {
  private readonly waiting: ((result: IteratorResult<T>) => void)[] = [];
  private readonly buffered: T[] = [];
  private closed = false;

  push(value: T): void {
    const next = this.waiting.shift();
    if (next !== undefined) {
      next({ value, done: false });
      return;
    }
    this.buffered.push(value);
  }

  close(): void {
    this.closed = true;
    for (const waiter of this.waiting.splice(0)) {
      waiter({ value: undefined as never, done: true });
    }
  }

  async *iterate(): AsyncGenerator<T> {
    for (;;) {
      const buffered = this.buffered.shift();
      if (buffered !== undefined) {
        yield buffered;
        continue;
      }
      if (this.closed) return;
      const result = await new Promise<IteratorResult<T>>((resolve) => {
        this.waiting.push(resolve);
      });
      if (result.done === true) return;
      yield result.value;
    }
  }
}

/** What the scripted daemon answers with. */
export interface FooterScript {
  /** May answer late, so a case can land a push before the answer does. */
  interrupt?: (req: InterruptRequest) => InterruptResponse | Promise<InterruptResponse>;
  /** Answers a child row's X; finishes successfully when absent. */
  finishWorkspace?: (req: FinishWorkspaceRequest) => FinishWorkspaceResponse;
}

/** Every request the scripted daemon received, in order. */
export interface FooterCalls {
  watchFooter: WatchFooterRequest[];
  interrupt: InterruptRequest[];
  finishWorkspace: FinishWorkspaceRequest[];
}

export interface Harness {
  ctx: AppContext;
  calls: FooterCalls;
  sink: RecordingSink;
  tail: Channel<WatchFooterResponse>;
}

/** A context whose client speaks to the scripted daemon. */
export function harness(script: FooterScript = {}): Harness {
  const calls: FooterCalls = { watchFooter: [], interrupt: [], finishWorkspace: [] };
  const sink = new RecordingSink();
  const tail = new Channel<WatchFooterResponse>();
  const transport = createRouterTransport(({ service }) => {
    service(AgentRepl, {
      watchFooter: async function* (req) {
        calls.watchFooter.push(req);
        yield* tail.iterate();
      },
      finishWorkspace: (req) => {
        calls.finishWorkspace.push(req);
        return (
          script.finishWorkspace?.(req) ??
          create(FinishWorkspaceResponseSchema, { result: { case: "success", value: { outcome: { case: "finished", value: {} } } } })
        );
      },
      interrupt: async (req) => {
        calls.interrupt.push(req);
        return (await script.interrupt?.(req)) ?? interruptSuccess("interruptedTurn");
      },
    });
  });
  return {
    calls,
    sink,
    tail,
    ctx: testAppContext({
      client: createAgentReplClient(transport),
      workspace: WORKSPACE,
      ticker: createTicker(1000),
      failures: sink,
      composerEnabled: false,
    }),
  };
}

/**
 * An Interrupt success carrying OUTCOME (`interrupted_detached` and
 * `interrupted_revisions` take COUNT).
 */
export function interruptSuccess(
  outcome:
    | "interruptedTurn"
    | "interruptedDetached"
    | "interruptedRevisions"
    | "nothingRunning"
    | "mergeQueueOffered"
    | "turnStillRunning",
  count = 0n,
): InterruptResponse {
  return create(InterruptResponseSchema, {
    result: {
      case: "success",
      value: {
        outcome:
          outcome === "interruptedDetached" || outcome === "interruptedRevisions"
            ? { case: outcome, value: { count } }
            : outcome === "turnStillRunning"
              ? { case: outcome, value: { turn: { value: "t1" } } }
              : { case: outcome, value: {} },
      },
    },
  });
}

/** The are-you-sure challenge, the one refusal arm that is not a dead end. */
export function confirmRequired(liveAgentCount: bigint): InterruptResponse {
  return interruptRefused("confirmRequired", { liveAgentCount });
}

/** Any refusal arm, by its generated case name and its own init. */
export function interruptRefused(
  arm: string,
  value: Record<string, unknown> = {},
): InterruptResponse {
  return create(InterruptResponseSchema, {
    result: {
      case: "error",
      value: { kind: { case: arm as never, value: value as never } },
    },
  });
}

/** A feed id. */
export function feedId(value: string): FeedId {
  return create(FeedIdSchema, { value });
}

/** A cause line, as every fault status carries one. */
const QUIET_CAUSE = { at: { atMs: 0n }, text: "agent-repl hit a fault" };

/**
 * The quietest legal activity for STATUSCASE: the account's usage, never
 * observed, or, for a status that never shows it, that status's own cause or
 * blockers.
 */
export function quietActivity(statusCase: string): Record<string, unknown> {
  if (USAGE_BEARING_ARMS.includes(statusCase)) return usageActivity(statusCase);
  if (statusCase === "vendorFault") return { line: { case: "cause", value: { cause: QUIET_CAUSE } } };
  if (statusCase === "networkFault") return { cause: QUIET_CAUSE };
  if (statusCase === "finishing") return { at: { atMs: 0n }, blockers: { text: "a turn is in flight" } };
  return QUIET_CAUSE;
}

/** The idle status, the quietest legal one. */
export function idleStatus(): FooterStatus["status"] {
  return {
    case: "idle",
    value: create(FooterStatusIdleSchema, {
      substatus: { case: "ready", value: create(FooterSubStatusIdleReadySchema, {}) },
      activity: quietActivity("idle"),
    }),
  };
}

/** What a test varies about the strip. */
export interface StripInit {
  status?: FooterStatus["status"];
  /** Set to make the clock live; unset draws the idle dash and no stop. */
  turnStartedAtMs?: bigint;
  /** Set (with the start) to make the clock the most recent turn's, frozen. */
  turnEndedAtMs?: bigint;
  tokens?: MessageInitShape<typeof FooterTokensCellSchema>;
  liveWork?: MessageInitShape<typeof FooterLiveWorkChipsSchema>;
  /** A deploy in progress, drawn over the status's own line. */
  deploy?: MessageInitShape<typeof FooterStatusActivityUpdateSchema>;
}

/** A strip carrying STATUS and whatever else the test cares about. */
export function strip(init: StripInit = {}): FooterStrip {
  return create(FooterStripSchema, {
    status: { status: init.status ?? idleStatus() },
    clock: { turnStartedAtMs: init.turnStartedAtMs, turnEndedAtMs: init.turnEndedAtMs },
    tokens: init.tokens ?? { input: { text: "0 in" } },
    liveWork: init.liveWork ?? {},
    deploy: init.deploy,
  });
}

/** What a test varies about the expanded section. */
export interface ExpandedInit {
  /** The account's usage figures; absent for an account never observed. */
  usage?: Record<string, unknown>;
  tokens?: MessageInitShape<typeof FooterExpandedTokensSchema>;
  agents?: readonly MessageInitShape<typeof FooterAgentRowSchema>[];
  tasks?: readonly MessageInitShape<typeof FooterTaskRowSchema>[];
  shells?: readonly MessageInitShape<typeof FooterShellRowSchema>[];
  monitors?: readonly MessageInitShape<typeof FooterMonitorRowSchema>[];
  children?: readonly MessageInitShape<typeof FooterChildRowSchema>[];
  subscriptions?: readonly MessageInitShape<typeof FooterChildRowSchema>[];
  crons?: readonly MessageInitShape<typeof FooterCronRowSchema>[];
  wakeup?: MessageInitShape<typeof FooterWakeupRowSchema>;
}

/**
 * Every panel, populated as the daemon always populates them: the token
 * lines and the usage are ALWAYS SET (with no value until one is known) and every
 * row list exists even when it is empty.
 */
export function expanded(init: ExpandedInit = {}): FooterExpanded {
  return create(FooterExpandedSchema, {
    tokens: {
      ...(init.tokens ?? {
        contextGrowth: {},
        input: {},
        cacheRead: {},
        cacheWrite: {},
        output: {},
        thinking: {},
        firstToken: {},
      }),
      usage: usageLine({ usage: init.usage }) as never,
    },
    agents: { rows: [...(init.agents ?? [])] },
    tasks: { rows: [...(init.tasks ?? [])] },
    shells: { rows: [...(init.shells ?? [])] },
    monitors: { rows: [...(init.monitors ?? [])] },
    crons: { rows: [...(init.crons ?? [])], wakeup: init.wakeup },
    children: { rows: [...(init.children ?? [])] },
    subscriptions: { rows: [...(init.subscriptions ?? [])] },
  });
}

/** A whole view. */
export function footerView(
  init: { strip?: FooterStrip; expanded?: FooterExpanded; compactionProgress?: string } = {},
): FooterView {
  return create(FooterViewSchema, {
    strip: init.strip ?? strip(),
    expanded: init.expanded ?? expanded(),
    compactionProgress: init.compactionProgress === undefined ? undefined : { text: init.compactionProgress },
  });
}

/** One push carrying VIEW. */
export function pushView(view: FooterView): WatchFooterResponse {
  return create(WatchFooterResponseSchema, { footer: view });
}

// ---- the panels' row fixtures, shared by the footer suites ---------------

/** The instant every footer suite fakes as now; the fixtures' clocks hang off it. */
export const FOOTER_TEST_NOW = 1_800_000_000_000;
const NOW = FOOTER_TEST_NOW;

/** A jump resolving to the bubble ID. */
export function toEntry(id: string) {
  return { target: { case: "entry" as const, value: feedId(id) } };
}

/** One live subagent row. */
export const AGENT_ROW = {
  work: { value: "work-a" },
  jump: toEntry("bubble-1"),
  label: { text: "Explore" },
  description: { text: "sweep the repo" },
  tokens: { text: "12.4k" },
  runtime: { startedAtMs: BigInt(NOW - 65_000) },
  state: { case: "running" as const, value: {} },
  model: { name: "claude-sonnet-5" },
};

/** One live shell row. */
export const SHELL_ROW = {
  work: { value: "work-s" },
  jump: toEntry("shell-1"),
  command: { text: "npm run build" },
  runtime: { startedAtMs: BigInt(NOW - 5000) },
};

/** One live monitor row. */
export const MONITOR_ROW = {
  work: { value: "work-m" },
  jump: toEntry("monitor-card"),
  description: { text: "watching the deploy" },
  runtime: { startedAtMs: BigInt(NOW - 90_000) },
};

/** One open child row. */
export const CHILD_ROW = {
  name: { text: "fix-flaky" },
  mark: { arm: { name: "thinking" } },
  shortSummary: { text: "Fix the flaky reconnect test" },
  select: { target: { id: "ws-child" } },
  tokens: { text: "88.1k" },
  runtime: { startedAtMs: BigInt(NOW - 125_000) },
  model: { text: "Opus 5" },
};

/** One scheduled job row. */
export const CRON_ROW = {
  schedule: { text: "every 5 min" },
  prompt: { text: "check the queue" },
};

/** One tracker task, so the tasks panel has an entry. */
export const TASK_ROW = { status: { status: { case: "pending" as const, value: {} } }, subject: { text: "x" } };

