// @vitest-environment jsdom
import { createRevealRelay } from "../../src/lifecycle/reveal-relay.js";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { create } from "@bufbuild/protobuf";
import { Code, ConnectError, createRouterTransport } from "@connectrpc/connect";
import { Zettel } from "../../../proto/gen/ts/zettel/v1/service_pb";
import {
  AdoptWebWorkspaceErrorSchema,
  AdoptWebWorkspaceResponseSchema,
  WebWorkspacePageSchema,
  type AdoptWebWorkspaceResponse,
} from "../../../proto/gen/ts/zettel/v1/endpoint_adopt_web_workspace_pb";
import {
  DaemonShutdownAnnouncedSchema,
  WatchDaemonResponseSchema,
  type DaemonDrainScheduled,
  type DaemonShutdownAnnounced,
  type WatchDaemonResponse,
} from "../../../proto/gen/ts/zettel/v1/endpoint_watch_daemon_pb";
import {
  DaemonDrainScheduledSchema,
  type NewsDigestStanding,
} from "../../../proto/gen/ts/zettel/v1/endpoint_watch_daemon_pb";
import { WatchWebWorkspaceResponseSchema } from "../../../proto/gen/ts/zettel/v1/endpoint_watch_web_workspace_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import {
  OpenExternalResponseSchema,
  type OpenExternalResponse,
} from "../../../proto/gen/ts/zettel/v1/endpoint_open_external_pb";
import { callUnary } from "../../src/rpc/unary.js";
import type { FailureKind } from "../../../proto/gen/ts/frontend/v1/failure_pb";
import type { Ticker } from "../../src/clock.js";
import type { ClientFailureArm, FailureSink } from "../../src/failure/sink.js";
import type { NewsDigestHandle } from "../../src/news-digest/news-digest.js";
import { createZettelClient } from "../../src/rpc/client.js";
import { type AppContext } from "../../src/rpc/context.js";
import { testAppContext } from "../rpc/app-context.js";
import { MalformedView } from "../../src/rpc/malformed.js";
import {
  ADOPT_INITIAL_MS,
  AdoptionFailed,
  adoptAtBoot,
  adoptInPlace,
  webPage,
  announceShutdown,
  createRestartNotices,
  drainLine,
  classifyAdoptionRefusal,
  drainReasonText,
  isDeployShutdown,
  restartingLine,
  quietWindowMs,
  shutdownCauseText,
  bindSessionIdentity,
  startLifecycle,
  workspaceMoved,
  type LifecycleDeps,
} from "../../src/lifecycle/lifecycle.js";
import type { PromptEcho } from "../../src/prompt-echo.js";
import { createWorkspaceMove, type WorkspaceMove } from "../../src/footer/moved.js";
import { createRestartStanding, type RestartStanding } from "../../src/footer/restart-line.js";
import { WebWorkspaceSessionIdentitySchema } from "../../../proto/gen/ts/zettel/v1/endpoint_watch_web_workspace_pb";
import { createLogger } from "../../src/log.js";
import { captureLogRecords, forwardedRecords, recordFor } from "../log-capture.js";
import { WebappBuildUnknown } from "../../src/webapp-build.js";
import { recordingFailures, type RecordingFailures } from "../failure-sink.js";

const log = createLogger("webapp.test.lifecycle.lifecycle");

const WORKSPACE = create(WorkspaceRefSchema, { id: "ws-1", dir: "/w" });
const NOW = 1_700_000_000_000;

/**
 * `startLifecycle` reads THIS page's own build (`readWebappBuild`) before it
 * opens anything, off the document's own built entry `<script>` tag — a tag
 * the real page never runs without, since Vite writes it. Every test in this
 * file gets the same stand-in so `startLifecycle` is called the way it is in
 * production, and each test starts and ends with a clean `<head>`.
 */
beforeEach(() => {
  const entry = document.createElement("script");
  entry.setAttribute("type", "module");
  entry.setAttribute("src", "/assets/index-testbuild.js");
  document.head.append(entry);
});
afterEach(() => {
  document.head.innerHTML = "";
});

/** Records every report/retract/suppress, so a test can assert the arms. */
class RecordingSink implements FailureSink {
  readonly reported: FailureKind[] = [];
  readonly retracted: ClientFailureArm[] = [];
  readonly suppressed: Array<[ClientFailureArm, number]> = [];
  report(kind: FailureKind): void {
    this.reported.push(kind);
  }
  retract(arm: ClientFailureArm): void {
    this.retracted.push(arm);
  }
  suppress(arm: ClientFailureArm, untilMs: number): void {
    this.suppressed.push([arm, untilMs]);
  }
}

/** A ticker whose instant a test moves by hand. */
function fakeTicker(): Ticker & { set(nowMs: number): void } {
  let now = NOW;
  const listeners = new Set<(nowMs: number) => void>();
  return {
    now: () => now,
    subscribe(fn) {
      listeners.add(fn);
      return () => listeners.delete(fn);
    },
    set(nowMs: number) {
      now = nowMs;
      for (const fn of [...listeners]) fn(nowMs);
    },
  };
}

const reason = (kind: "deploy" | "maintenance" | "operator", note = "the operator asked") => {
  if (kind === "deploy") return { kind: { case: "deploy" as const, value: {} } } as never;
  if (kind === "maintenance") return { kind: { case: "maintenance" as const, value: {} } } as never;
  return { kind: { case: "operator" as const, value: { note } } } as never;
};

const drain = (atMs: number, reasonInit: unknown): DaemonDrainScheduled =>
  create(DaemonDrainScheduledSchema, {
    atMs: BigInt(atMs),
    reason: reasonInit as never,
  });

const announced = (init: {
  address?: string;
  cause: unknown;
  outageMs: number;
  mintedAtMs: number;
}): DaemonShutdownAnnounced =>
  create(DaemonShutdownAnnouncedSchema, {
    address: init.address,
    cause: init.cause as never,
    expectedOutageMs: BigInt(init.outageMs),
    mintedAtMs: BigInt(init.mintedAtMs),
  });

// ---------------------------------------------------------------------------

describe("drainReasonText", () => {
  const table: ReadonlyArray<readonly [string, unknown, string]> = [
    ["deploy", { kind: { case: "deploy", value: {} } }, "deploy"],
    ["maintenance", { kind: { case: "maintenance", value: {} } }, "maintenance"],
    ["operator", { kind: { case: "operator", value: { note: "swapping disks" } } }, "swapping disks"],
  ];
  for (const [name, init, expected] of table) {
    it(`words the ${name} arm`, () => {
      expect(drainReasonText(init as never, "DrainReason")).toBe(expected);
    });
  }

  it("refuses a reason that names no arm", () => {
    expect(() => drainReasonText({ kind: {} } as never, "DrainReason")).toThrow(MalformedView);
  });
});

describe("shutdownCauseText", () => {
  it("words the rollout arm", () => {
    expect(shutdownCauseText({ kind: { case: "selfMergeRollout", value: {} } } as never)).toBe(
      "rollout",
    );
  });

  it("words a scheduled drain as its own reason", () => {
    expect(
      shutdownCauseText({
        kind: {
          case: "scheduledDrain",
          value: { reason: { kind: { case: "deploy", value: {} } } },
        },
      } as never),
    ).toBe("deploy");
  });

  it("words an immediate shutdown as its own reason", () => {
    expect(
      shutdownCauseText({
        kind: {
          case: "immediate",
          value: { reason: { kind: { case: "operator", value: { note: "now" } } } },
        },
      } as never),
    ).toBe("now");
  });

  it("refuses a cause that names no arm", () => {
    expect(() => shutdownCauseText({ kind: {} } as never)).toThrow(MalformedView);
  });
});

describe("quietWindowMs", () => {
  it("is the whole outage for a receiver that read it as it was minted", () => {
    const a = announced({
      cause: { kind: { case: "selfMergeRollout", value: {} } },
      outageMs: 8000,
      mintedAtMs: NOW,
    });
    expect(quietWindowMs(a, NOW)).toBe(8000);
  });

  it("shortens for a late receiver rather than restarting the window", () => {
    const a = announced({
      cause: { kind: { case: "selfMergeRollout", value: {} } },
      outageMs: 8000,
      mintedAtMs: NOW,
    });
    expect(quietWindowMs(a, NOW + 3000)).toBe(5000);
  });

  it("clamps a window that has already elapsed to zero", () => {
    const a = announced({
      cause: { kind: { case: "selfMergeRollout", value: {} } },
      outageMs: 8000,
      mintedAtMs: NOW,
    });
    expect(quietWindowMs(a, NOW + 20_000)).toBe(0);
  });
});

/** An announced shutdown for CAUSE, with ADDRESS when it hands over. */
const shutdown = (cause: unknown, address?: string): DaemonShutdownAnnounced =>
  announced({ address, cause: { kind: cause }, outageMs: 8000, mintedAtMs: NOW });

const ROLLOUT = { case: "selfMergeRollout", value: {} };

describe("drainLine", () => {
  it.each([
    ["maintenance", "maintenance"],
    ["operator", "the operator asked"],
  ] as const)("carries the %s reason's arm beside its words, and the instant", (arm, words) => {
    expect(drainLine(drain(NOW + 252_000, reason(arm)))).toEqual({
      arm: "restartScheduled",
      cause: arm,
      words,
      atMs: NOW + 252_000,
    });
  });

  it("refuses a schedule carrying no reason", () => {
    expect(() => drainLine(create(DaemonDrainScheduledSchema, { atMs: 1n }))).toThrow(MalformedView);
  });
});

describe("restartingLine", () => {
  it("carries the cause's arm, its words, and when the daemon is expected back", () => {
    expect(restartingLine(shutdown({ case: "immediate", value: { reason: reason("maintenance") } }), NOW + 8000)).toEqual({
      arm: "restarting",
      cause: "immediate",
      words: "maintenance",
      atMs: NOW + 8000,
    });
  });

  it("refuses an announcement carrying no cause", () => {
    expect(() =>
      restartingLine(create(DaemonShutdownAnnouncedSchema, { expectedOutageMs: 1n, mintedAtMs: 1n }), NOW),
    ).toThrow(MalformedView);
  });
});

// ---------------------------------------------------------------------------

function restartContext(failures: FailureSink = new RecordingSink()): AppContext {
  return testAppContext({
    client: createZettelClient(createRouterTransport(({ service }) => service(Zettel, {}))),
    workspace: WORKSPACE,
    ticker: fakeTicker(),
    failures,
    composerEnabled: false,
  });
}

describe("createRestartNotices: a deploy raises no line, it pulses the sidebar title", () => {
  const handover = () => shutdown(ROLLOUT, "127.0.0.1:9");
  let restart: RestartStanding;
  let states: boolean[];
  const mount = () => createRestartNotices(restart, (d) => states.push(d));
  beforeEach(() => {
    restart = createRestartStanding();
    states = [];
  });

  it("pulses and raises nothing for a deploy-reasoned drain schedule", () => {
    mount().showDrain(drain(NOW + 60_000, reason("deploy")));
    expect([restart.current(), states.at(-1)]).toEqual([null, true]);
  });

  it("stops pulsing when the deploy's drain schedule is cancelled", () => {
    const notices = mount();
    notices.showDrain(drain(NOW + 60_000, reason("deploy")));
    notices.clearDrain();
    expect(states.at(-1)).toBe(false);
  });

  it("pulses and raises nothing for a deploy's handover restart", () => {
    mount().showRestarting(handover(), NOW + 8000);
    expect([restart.current(), states.at(-1)]).toEqual([null, true]);
  });

  it("stops pulsing when the daemon answers again", () => {
    const notices = mount();
    notices.showRestarting(handover(), NOW + 8000);
    notices.clearRestarting();
    expect(states.at(-1)).toBe(false);
  });

  it("pulses and raises nothing for an immediate stop whose reason is a deploy", () => {
    mount().showRestarting(shutdown({ case: "immediate", value: { reason: reason("deploy") } }), NOW + 8000);
    expect([restart.current(), states.at(-1)]).toEqual([null, true]);
  });

  it("does not pulse for a maintenance drain, which raises its line", () => {
    mount().showDrain(drain(NOW + 60_000, reason("maintenance")));
    expect([restart.current()?.arm, states.at(-1)]).toEqual(["restartScheduled", false]);
  });

  it("does not pulse for a rollout with no successor, a plain bounce", () => {
    mount().showRestarting(shutdown(ROLLOUT), NOW + 8000);
    expect(states.at(-1)).toBe(false);
  });

  it("stops pulsing once the page went quiet", () => {
    const notices = mount();
    notices.showDrain(drain(NOW + 60_000, reason("deploy")));
    notices.goQuiet();
    expect(states.at(-1)).toBe(false);
  });
});

describe("createRestartNotices", () => {
  let restart: RestartStanding;
  beforeEach(() => {
    restart = createRestartStanding();
  });

  it("raises nothing on a healthy page", () => {
    createRestartNotices(restart);
    expect(restart.current()).toBeNull();
  });

  it("takes the line down when the schedule is cancelled", () => {
    const notices = createRestartNotices(restart);
    notices.showDrain(drain(NOW + 60_000, reason("maintenance")));
    notices.clearDrain();
    expect(restart.current()).toBeNull();
  });

  it("lets an announced restart win over a schedule that has not fired", () => {
    const notices = createRestartNotices(restart);
    notices.showDrain(drain(NOW + 60_000, reason("maintenance")));
    notices.showRestarting(shutdown(ROLLOUT), NOW + 8000);
    expect(restart.current()?.arm).toBe("restarting");
  });

  it("falls back to the standing schedule when the daemon answers again", () => {
    const notices = createRestartNotices(restart);
    notices.showDrain(drain(NOW + 60_000, reason("maintenance")));
    notices.showRestarting(shutdown(ROLLOUT), NOW + 8000);
    notices.clearRestarting();
    expect(restart.current()?.arm).toBe("restartScheduled");
  });

  it("raises nothing once the page went quiet, since nothing follows it", () => {
    const notices = createRestartNotices(restart);
    notices.goQuiet();
    notices.showDrain(drain(NOW + 60_000, reason("maintenance")));
    expect(restart.current()).toBeNull();
  });

  it("takes a standing line down when the page goes quiet", () => {
    const notices = createRestartNotices(restart);
    notices.showDrain(drain(NOW + 60_000, reason("maintenance")));
    notices.goQuiet();
    expect(restart.current()).toBeNull();
  });

  it("takes a standing line down on dispose", () => {
    const notices = createRestartNotices(restart);
    notices.showDrain(drain(NOW + 60_000, reason("maintenance")));
    notices.dispose();
    expect(restart.current()).toBeNull();
  });

  it.each(["clearDrain", "clearRestarting"] as const)("raises nothing anew on %s when that never stood", (clear) => {
    // Arrange
    const raised: unknown[] = [];
    const notices = createRestartNotices({ stand: (line) => raised.push(line) });
    // Act
    notices[clear]();
    // Assert
    expect(raised).toEqual([]);
  });
});

// ---------------------------------------------------------------------------

/** A daemon whose two lifecycle streams yield what the test scripts. */
function lifecycleClient(script: {
  web?: () => AsyncIterable<WatchWebWorkspaceResponseInit>;
  daemon?: () => AsyncIterable<WatchDaemonResponse>;
  adopt?: () => AdoptWebWorkspaceResponse | Promise<AdoptWebWorkspaceResponse>;
  openExternal?: () => OpenExternalResponse;
}) {
  const state = {
    adoptCalls: 0,
    webRequests: [] as Array<{ webappBuild: string }>,
    daemonRequests: [] as Array<{ client: string | undefined }>,
  };
  const transport = createRouterTransport(({ service }) => {
    service(Zettel, {
      watchWebWorkspace: async function* (request) {
        state.webRequests.push({ webappBuild: request.webappBuild });
        for await (const push of script.web?.() ?? []) {
          yield create(WatchWebWorkspaceResponseSchema, push as never);
        }
        await new Promise<never>(() => undefined);
      },
      watchDaemon: async function* (request) {
        state.daemonRequests.push({ client: request.client.case });
        for await (const push of script.daemon?.() ?? []) yield push;
        await new Promise<never>(() => undefined);
      },
      openExternal: () => script.openExternal?.() ?? create(OpenExternalResponseSchema, { result: { case: "success", value: {} } }),
      adoptWebWorkspace: () => {
        state.adoptCalls += 1;
        return (
          script.adopt?.() ??
          create(AdoptWebWorkspaceResponseSchema, {
            result: { case: "success", value: { page: AGENT_PAGE, webappBuild: "testbuild" } },
          })
        );
      },
    });
  });
  return { client: createZettelClient(transport), state };
}

type WatchWebWorkspaceResponseInit =
  | { push: { case: "transferred"; value: { address: string } } }
  | { push: { case: "revealRow"; value: { row: { value: string } } } }
  | { push: { case: "promptEcho"; value: { turn: { value: string }; submittedAtUnixMs: bigint } } }
  | {
      push: {
        case: "sessionIdentity";
        value: { zettelSessionId: string; claudeSessionId: string };
      };
    };

function lifecycleContext(
  client: ReturnType<typeof lifecycleClient>["client"],
  failures: FailureSink,
  ticker: Ticker,
): AppContext {
  return testAppContext({ client, workspace: WORKSPACE, ticker, failures, composerEnabled: false });
}

/** A news digest overlay that draws nothing: these tests are not about it. */
const NO_DIGEST: Pick<NewsDigestHandle, "apply"> = { apply: () => undefined };

/** A prompt echo timing that times nothing: these tests are not about it. */
const NO_ECHO: Pick<PromptEcho, "echoed"> = { echoed: () => undefined };

/** The deps a lifecycle needs, raising restarts on RESTART, recording a move on MOVE. */
function lifecycleDeps(restart: RestartStanding, move: WorkspaceMove = createWorkspaceMove()): LifecycleDeps {
  return { restart, deployPulseHost: document.createElement("div"), newsDigest: NO_DIGEST, reveals: createRevealRelay(), promptEcho: NO_ECHO, workspaceMove: move };
}

/** Let the transport's zero-delay frames land without moving the clock. */
async function settle(): Promise<void> {
  for (let i = 0; i < 20; i += 1) await vi.advanceTimersByTimeAsync(0);
}

describe("startLifecycle: a row the daemon asks the page to reveal", () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  it("hands the web stream's reveal_row to the reveal relay", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const revealed: string[] = [];
    const reveal = async function* (): AsyncIterable<WatchWebWorkspaceResponseInit> {
      yield { push: { case: "revealRow", value: { row: { value: "row-merge-head" } } } };
    };
    const { client } = lifecycleClient({ web: reveal });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, {
      ...lifecycleDeps(restart),
      reveals: { request: (row) => revealed.push(row.value) },
    });
    await settle();
    handle.dispose();
    // ASSERT
    expect(revealed).toEqual(["row-merge-head"]);
  });
});

describe("startLifecycle: a prompt echo the daemon hands back", () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  it("hands the web stream's prompt_echo to the prompt echo timing", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const echoed: [string, number][] = [];
    const echo = async function* (): AsyncIterable<WatchWebWorkspaceResponseInit> {
      yield { push: { case: "promptEcho", value: { turn: { value: "turn-7" }, submittedAtUnixMs: 1_700_000_000_123n } } };
    };
    const { client } = lifecycleClient({ web: echo });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, {
      ...lifecycleDeps(restart),
      promptEcho: { echoed: (turn, at) => echoed.push([turn, at]) },
    });
    await settle();
    handle.dispose();
    // ASSERT
    expect(echoed).toEqual([["turn-7", 1_700_000_000_123]]);
  });
});

describe("startLifecycle: the handover", () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  // THE NOTICE IS SENT ON THE FIRST OPEN ALONE: a re-homed page reopens its
  // web stream where the workspace is served now, which never carries it.
  let sent = false;
  beforeEach(() => {
    sent = false;
  });
  const transferred = async function* (): AsyncIterable<WatchWebWorkspaceResponseInit> {
    if (sent) return;
    sent = true;
    yield { push: { case: "transferred", value: { address: "127.0.0.1:8123" } } };
  };

  /** An in-place adoption by a daemon serving BUILD. */
  const adoptedOn = (build: string) => () =>
    create(AdoptWebWorkspaceResponseSchema, {
      result: { case: "success", value: { page: AGENT_PAGE, webappBuild: build } },
    });

  it("adopts the workspace in place, once", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client, state } = lifecycleClient({ web: transferred });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ASSERT
    expect(state.adoptCalls).toBe(1);
  });

  it("keeps every stream where it stands and draws no notice when the adopting daemon serves this page's build", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client } = lifecycleClient({ web: transferred });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    let moved = 0;
    ctx.onDaemonMoved(() => (moved += 1));
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    // ASSERT (before dispose: disposing takes the line down by design): the
    // page moves once, when its daemon ends its stream, never at the adoption.
    expect([moved, restart.current(), ctx.isQuiesced()]).toEqual([0, null, false]);
    handle.dispose();
  });

  it("records that it keeps its streams after an adoption on this page's build", async () => {
    // ARRANGE
    const h = captureLogRecords();
    const restart = createRestartStanding();
    const { client } = lifecycleClient({ web: transferred });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ASSERT
    expect((await forwardedRecords(h)).map((r) => r.operation)).toContain("lifecycle.adopted-in-place");
  });

  it("hands the move naming the successor to the footer's line when the adopting daemon serves another build", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const move = createWorkspaceMove();
    const { client } = lifecycleClient({ web: transferred, adopt: adoptedOn("another-build") });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart, move));
    await settle();
    handle.dispose();
    // ASSERT
    expect(move.current()).toBe("127.0.0.1:8123");
  });

  it("raises no restart for the move when the adopting daemon serves another build", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client } = lifecycleClient({ web: transferred, adopt: adoptedOn("another-build") });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    // ASSERT (before dispose: disposing takes the line down by design)
    expect(restart.current()).toBeNull();
    handle.dispose();
  });

  it("records no move while the adopting daemon serves this page's build", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const move = createWorkspaceMove();
    const { client } = lifecycleClient({ web: transferred });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart, move));
    await settle();
    handle.dispose();
    // ASSERT
    expect(move.current()).toBeNull();
  });

  it("records the other build at info", async () => {
    // ARRANGE
    const h = captureLogRecords();
    const restart = createRestartStanding();
    const { client } = lifecycleClient({ web: transferred, adopt: adoptedOn("another-build") });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ASSERT
    const record = recordFor(await forwardedRecords(h), "lifecycle.transferred-other-build");
    expect(record.level.case).toBe("info");
    expect(record.context).toMatchObject({ address: "127.0.0.1:8123" });
  });

  it("goes quiet when the in-place adoption is refused, recording it at error", async () => {
    // ARRANGE
    const h = captureLogRecords();
    const restart = createRestartStanding();
    const { client } = lifecycleClient({
      web: transferred,
      adopt: () =>
        create(AdoptWebWorkspaceResponseSchema, { result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } } }),
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    // ASSERT
    expect(ctx.isQuiesced()).toBe(true);
    handle.dispose();
    const record = recordFor(await forwardedRecords(h), "lifecycle.adopt-in-place-failed");
    expect(record.level.case).toBe("error");
    expect(record.context).toMatchObject({ address: "127.0.0.1:8123" });
  });

  it("keeps its streams when the in-place adoption's first call fails and the next one is answered", async () => {
    // ARRANGE: the 2026-12-23 13:54:02 handover, whose failed call left the
    // page quiet for good though the workspace was adopted half a second later.
    let calls = 0;
    const { client } = lifecycleClient({
      web: transferred,
      adopt: () => {
        calls += 1;
        if (calls === 1) throw new ConnectError("rollout: adopt: drain the held intake", Code.Internal);
        return adoptedOn("testbuild")();
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(createRestartStanding()));
    await settle();
    await vi.advanceTimersByTimeAsync(ADOPT_INITIAL_MS);
    // ASSERT
    expect([calls, ctx.isQuiesced(), ctx.isAdopting()]).toEqual([2, false, false]);
    handle.dispose();
  });

  /**
   * A lifecycle context recording, in order, the adoption latch's hold and
   * settle, each AdoptWebWorkspace call, and the page going quiet.
   */
  const latchRecorder = (adopt?: () => AdoptWebWorkspaceResponse) => {
    const events: string[] = [];
    const answer = adopt ?? adoptedOn("testbuild");
    const { client } = lifecycleClient({
      web: transferred,
      adopt: () => {
        events.push("adopt");
        return answer();
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    const hold = ctx.holdForAdoption.bind(ctx);
    const settled = ctx.adoptionSettled.bind(ctx);
    const quiesce = ctx.quiesce.bind(ctx);
    vi.spyOn(ctx, "holdForAdoption").mockImplementation(() => {
      events.push("hold");
      hold();
    });
    vi.spyOn(ctx, "adoptionSettled").mockImplementation(() => {
      events.push("settled");
      settled();
    });
    vi.spyOn(ctx, "quiesce").mockImplementation(() => {
      events.push("quiesce");
      quiesce();
    });
    return { ctx, events };
  };

  it("holds the adoption latch before it calls AdoptWebWorkspace", async () => {
    // ARRANGE
    const { ctx, events } = latchRecorder();
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(createRestartStanding()));
    await settle();
    handle.dispose();
    // ASSERT
    expect(events.slice(0, 2)).toEqual(["hold", "adopt"]);
  });

  it("settles the adoption latch once an adoption on this page's build answers", async () => {
    // ARRANGE
    const { ctx, events } = latchRecorder();
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(createRestartStanding()));
    await settle();
    handle.dispose();
    // ASSERT
    expect(events).toEqual(["hold", "adopt", "settled"]);
  });

  it("settles the adoption latch before going quiet for an adoption on another build", async () => {
    // ARRANGE
    const { ctx, events } = latchRecorder(adoptedOn("another-build"));
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(createRestartStanding()));
    await settle();
    handle.dispose();
    // ASSERT
    expect(events).toEqual(["hold", "adopt", "settled", "quiesce"]);
  });

  it("settles the adoption latch before going quiet when the in-place adoption is refused", async () => {
    // ARRANGE
    const { ctx, events } = latchRecorder(() =>
      create(AdoptWebWorkspaceResponseSchema, { result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } } }),
    );
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(createRestartStanding()));
    await settle();
    handle.dispose();
    // ASSERT
    expect(events).toEqual(["hold", "adopt", "settled", "quiesce"]);
  });

  /**
   * A lifecycle whose in-place adoption answers only when the test calls
   * `answer`, recording in order each AdoptWebWorkspace asked, the answer
   * given, and each OpenExternal asked.
   */
  const heldAdoption = () => {
    const events: string[] = [];
    let release: (() => void) | undefined;
    const { client, state } = lifecycleClient({
      web: transferred,
      adopt: () => {
        events.push("adopt");
        return new Promise<AdoptWebWorkspaceResponse>((resolve) => {
          release = () => resolve(adoptedOn("testbuild")());
        });
      },
      openExternal: () => {
        events.push("open-external");
        return create(OpenExternalResponseSchema, { result: { case: "success", value: {} } });
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    const answer = (): void => {
      events.push("adoption-answered");
      release?.();
    };
    return { ctx, events, state, answer };
  };

  it("sends AdoptWebWorkspace at once while its own adoption latch is held", async () => {
    // ARRANGE
    const { ctx, state, answer } = heldAdoption();
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(createRestartStanding()));
    await settle();
    const adoptCallsBeforeAnswer = state.adoptCalls;
    answer();
    await settle();
    handle.dispose();
    // ASSERT
    expect(adoptCallsBeforeAnswer).toBe(1);
  });

  it("sends a unary call issued after the move only once the in-place adoption answers", async () => {
    // ARRANGE
    const { ctx, events, answer } = heldAdoption();
    const handle = startLifecycle(ctx, lifecycleDeps(createRestartStanding()));
    await settle();
    // ACT
    const call = callUnary(
      ctx,
      "OpenExternal",
      (client) => client.openExternal({ workspace: WORKSPACE, url: "https://example.test" }),
      OpenExternalResponseSchema,
    );
    await settle();
    answer();
    await settle();
    await call;
    handle.dispose();
    // ASSERT
    expect(events).toEqual(["adopt", "adoption-answered", "open-external"]);
  });

  it("carries this page's own webapp build on the WatchWebWorkspace request", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client, state } = lifecycleClient({ web: transferred });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ASSERT: read off the entry tag `beforeEach` above wrote into the
    // document. The adoption reopens nothing, so the one open is the only one.
    expect(state.webRequests).toEqual([{ webappBuild: "testbuild" }]);
  });

  it("quiesces the page on another build, so nothing more is sent on this client", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client } = lifecycleClient({ web: transferred, adopt: adoptedOn("another-build") });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ASSERT
    expect(ctx.isQuiesced()).toBe(true);
  });

  it("does not dial the successor, which is a different origin", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client } = lifecycleClient({ web: transferred });
    const first = client;
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ASSERT: the client the page holds is untouched — no transport was built.
    expect(ctx.client).toBe(first);
  });

  it("files no unreachable card for the streams the handover stopped", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const sink = new RecordingSink();
    const { client } = lifecycleClient({ web: transferred });
    const ctx = lifecycleContext(client, sink, fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    await vi.advanceTimersByTimeAsync(10_000);
    handle.dispose();
    // ASSERT
    expect(sink.reported.map((k) => k.kind.case)).not.toContain("daemonUnreachable");
  });

  it("throws rather than opening WatchWebWorkspace when the page has no built entry tag", async () => {
    // ARRANGE: remove the entry tag `beforeEach` above wrote.
    document.head.innerHTML = "";
    const restart = createRestartStanding();
    const { client, state } = lifecycleClient({ web: transferred });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT + ASSERT
    expect(() => startLifecycle(ctx, lifecycleDeps(restart))).toThrow(WebappBuildUnknown);
    await settle();
    expect(state.webRequests).toEqual([]);
  });

  it("refuses a web-link push naming no arm", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const sink = new RecordingSink();
    const { client } = lifecycleClient({
      web: async function* () {
        yield {} as WatchWebWorkspaceResponseInit;
      },
    });
    const ctx = lifecycleContext(client, sink, fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ASSERT: the core files the unreadable frame rather than tearing down.
    expect(sink.reported.map((k) => k.kind.case)).toContain("frameUndecodable");
  });
});

describe("startLifecycle: the daemon stream", () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  it("sets data-deploying on the pulse host for a deploy's drain, raising no line", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const pulseHost = document.createElement("div");
    const { client } = lifecycleClient({
      daemon: async function* () {
        yield create(WatchDaemonResponseSchema, {
          push: { case: "drainScheduled", value: drain(NOW + 60_000, reason("deploy")) },
        });
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, { ...lifecycleDeps(restart), deployPulseHost: pulseHost });
    await settle();
    // ASSERT
    expect(pulseHost.hasAttribute("data-deploying")).toBe(true);
    expect(restart.current()).toBeNull();
    handle.dispose();
  });

  it("raises the standing drain", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client } = lifecycleClient({
      daemon: async function* () {
        yield create(WatchDaemonResponseSchema, {
          push: { case: "drainScheduled", value: drain(NOW + 60_000, reason("maintenance")) },
        });
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    // ASSERT (before dispose: disposing takes the line down by design)
    expect(restart.current()).toMatchObject({ arm: "restartScheduled", words: "maintenance" });
    handle.dispose();
  });

  it("hands the news digest standing to the overlay", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const applied: NewsDigestStanding[] = [];
    const { client } = lifecycleClient({
      daemon: async function* () {
        yield create(WatchDaemonResponseSchema, {
          push: { case: "newsDigest", value: { standing: { case: "none", value: {} } } },
        });
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, {
      ...lifecycleDeps(restart),
      newsDigest: { apply: (standing) => applied.push(standing) },
    });
    await settle();
    handle.dispose();
    // ASSERT
    expect(applied.map((standing) => standing.standing.case)).toEqual(["none"]);
  });

  it("names the webview client on the WatchDaemon request", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client, state } = lifecycleClient({});
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ASSERT: the daemon refuses a WatchDaemon naming no client (REQUIRED oneof).
    expect(state.daemonRequests).toEqual([{ client: "webview" }]);
  });

  it("suppresses the unreachable card for exactly the announced window", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const sink = new RecordingSink();
    const { client } = lifecycleClient({
      daemon: async function* () {
        yield create(WatchDaemonResponseSchema, {
          push: {
            case: "shutdownAnnounced",
            value: announced({
              cause: { kind: { case: "selfMergeRollout", value: {} } },
              outageMs: 8000,
              mintedAtMs: NOW,
            }),
          },
        });
      },
    });
    const ctx = lifecycleContext(client, sink, fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ASSERT
    expect(sink.suppressed).toEqual([["daemonUnreachable", NOW + 8000]]);
  });

  it("takes the restarting notice down when a stream that dropped reads again", async () => {
    // ARRANGE: the daemon answering is what ends an outage, not the countdown,
    // and a bounce takes every stream down together — so the FIRST stream to
    // read again is the daemon being back.
    const restart = createRestartStanding();
    const { client } = lifecycleClient({
      daemon: async function* () {
        yield create(WatchDaemonResponseSchema, {
          push: {
            case: "shutdownAnnounced",
            value: announced({
              cause: { kind: { case: "selfMergeRollout", value: {} } },
              outageMs: 8000,
              mintedAtMs: NOW,
            }),
          },
        });
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    // ACT
    ctx.noteLinkRestored();
    // ASSERT
    expect(restart.current()).toBeNull();
    handle.dispose();
  });

  it("keeps the restarting notice while the announcing daemon's streams still push", async () => {
    // ARRANGE: the outgoing daemon goes on pushing on its standing streams
    // until it exits; a frame on a link that never dropped is not a new daemon.
    const restart = createRestartStanding();
    const { client } = lifecycleClient({
      daemon: async function* () {
        yield create(WatchDaemonResponseSchema, {
          push: {
            case: "shutdownAnnounced",
            value: announced({
              cause: { kind: { case: "selfMergeRollout", value: {} } },
              outageMs: 8000,
              mintedAtMs: NOW,
            }),
          },
        });
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    // ACT
    ctx.notePush();
    // ASSERT
    expect(restart.current()?.arm).toBe("restarting");
    handle.dispose();
  });

  it("stops listening for frames once disposed", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client } = lifecycleClient({});
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ACT / ASSERT: the line is gone with the mount, and a late frame or a
    // late reconnection reaches nothing that would draw on a page that is
    // gone.
    expect(() => ctx.notePush()).not.toThrow();
    expect(() => ctx.noteLinkRestored()).not.toThrow();
  });

  it("draws the restarting notice from the announcement", async () => {
    // ARRANGE: a plain bounce (no successor address). A deploy's handover
    // raises no line since 2026-09-27: its progress is the footer's.
    const restart = createRestartStanding();
    const { client } = lifecycleClient({
      daemon: async function* () {
        yield create(WatchDaemonResponseSchema, {
          push: {
            case: "shutdownAnnounced",
            value: announced({
              cause: { kind: { case: "selfMergeRollout", value: {} } },
              outageMs: 8000,
              mintedAtMs: NOW,
            }),
          },
        });
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    // ASSERT (before dispose: disposing takes the line down by design)
    expect(restart.current()).toMatchObject({ arm: "restarting", words: "rollout" });
    handle.dispose();
  });

  it("takes the drain down on a cancellation", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client } = lifecycleClient({
      daemon: async function* () {
        yield create(WatchDaemonResponseSchema, {
          push: { case: "drainScheduled", value: drain(NOW + 60_000, reason("deploy")) },
        });
        yield create(WatchDaemonResponseSchema, {
          push: { case: "drainCancelled", value: {} },
        });
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ASSERT
    expect(restart.current()).toBeNull();
  });

  it("refuses a daemon push naming no arm", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const sink = new RecordingSink();
    const { client } = lifecycleClient({
      daemon: async function* () {
        yield create(WatchDaemonResponseSchema, {});
      },
    });
    const ctx = lifecycleContext(client, sink, fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    handle.dispose();
    // ASSERT
    expect(sink.reported.map((k) => k.kind.case)).toContain("frameUndecodable");
  });
});

describe("workspaceMoved", () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  it("starts the same in-place adoption a transferred push does, for a refusal arm", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client, state } = lifecycleClient({});
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    // ACT
    const handled = workspaceMoved("127.0.0.1:7");
    await settle();
    // ASSERT
    expect([handled, state.adoptCalls, ctx.isQuiesced()]).toEqual([true, 1, false]);
    handle.dispose();
  });

  it("starts one adoption for a move raised again while one is answered", async () => {
    // ARRANGE
    const restart = createRestartStanding();
    const { client, state } = lifecycleClient({});
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    // ACT
    workspaceMoved("127.0.0.1:7");
    workspaceMoved("127.0.0.1:7");
    await settle();
    // ASSERT
    expect(state.adoptCalls).toBe(1);
    handle.dispose();
  });

  it("answers false when no lifecycle is mounted, rather than pretending it drew", () => {
    expect(workspaceMoved("127.0.0.1:7")).toBe(false);
  });
});

// ---------------------------------------------------------------------------

/** The two pages a daemon names. */
const AGENT_PAGE = { kind: { case: "agent" as const, value: {} } };
const THREAD_PAGE = { kind: { case: "thread" as const, value: {} } };

describe("adoptInPlace", () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  const answering = (response: () => AdoptWebWorkspaceResponse) => {
    const { client } = lifecycleClient({ adopt: response });
    return lifecycleContext(client, new RecordingSink(), fakeTicker());
  };

  it.each([
    ["an adoption on this page's build", { case: "success", value: { page: AGENT_PAGE, webappBuild: "testbuild" } }, "rehomed"],
    ["an adoption on another build", { case: "success", value: { page: AGENT_PAGE, webappBuild: "other" } }, "other-build"],
    ["a deferred transfer", { case: "error", value: { cause: { case: "transferDeferred", value: { page: AGENT_PAGE } } } }, "rehomed"],
    ["no transfer left to join", { case: "error", value: { cause: { case: "noTransferAnnounced", value: { page: AGENT_PAGE } } } }, "rehomed"],
  ])("answers %s as %s", async (_name, result, want) => {
    const ctx = answering(() => create(AdoptWebWorkspaceResponseSchema, { result: result as never }));
    await expect(adoptInPlace(ctx, "testbuild")).resolves.toBe(want);
  });

  it("throws a terminal refusal, as the boot does", async () => {
    const ctx = answering(() =>
      create(AdoptWebWorkspaceResponseSchema, { result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } } }),
    );
    await expect(adoptInPlace(ctx, "testbuild")).rejects.toBeInstanceOf(AdoptionFailed);
  });

  it("asks again after a call that failed at the transport, until the workspace is adopted", async () => {
    // ARRANGE
    let calls = 0;
    const ctx = answering(() => {
      calls += 1;
      if (calls < 3) throw new ConnectError("the daemon exited", Code.Unavailable);
      return create(AdoptWebWorkspaceResponseSchema, { result: { case: "success", value: { page: AGENT_PAGE, webappBuild: "testbuild" } } });
    });
    // ACT
    const moved = adoptInPlace(ctx, "testbuild", { initialMs: 250, maxMs: 5000, budgetMs: 60_000 });
    await vi.advanceTimersByTimeAsync(250);
    await vi.advanceTimersByTimeAsync(500);
    // ASSERT
    await expect(moved).resolves.toBe("rehomed");
    expect(calls).toBe(3);
  });

  it("gives up on a transport that never answers once the budget is spent, reporting it", async () => {
    // ARRANGE
    const { client } = lifecycleClient({
      adopt: () => {
        throw new ConnectError("no route", Code.Unavailable);
      },
    });
    const ticker = fakeTicker();
    const sink = new RecordingSink();
    const ctx = lifecycleContext(client, sink, ticker);
    const h = captureLogRecords();
    // ACT
    const failed = adoptInPlace(ctx, "testbuild", { initialMs: 250, maxMs: 250, budgetMs: 500 }).catch((err: unknown) => err);
    for (let i = 0; i < 4; i += 1) {
      ticker.set(ticker.now() + 250);
      await vi.advanceTimersByTimeAsync(250);
    }
    // ASSERT
    expect(((await failed) as AdoptionFailed).arm).toBe("transport");
    expect(sink.reported.map((k) => k.kind.case)).toContain("controlPlaneFailed");
    const record = recordFor(await forwardedRecords(h), "lifecycle.adopt-gave-up");
    expect(record.level.case).toBe("error");
    expect(record.context).toMatchObject({ arm: "transport" });
  });
});

describe("webPage", () => {
  it.each([
    ["agent", AGENT_PAGE, "agent"],
    ["thread", THREAD_PAGE, "thread"],
  ])("reads the %s page", (_name, page, want) => {
    expect(webPage(create(WebWorkspacePageSchema, page), "p")).toBe(want);
  });

  it("refuses an absent page and an unset kind", () => {
    expect(() => webPage(undefined, "p")).toThrow(MalformedView);
    expect(() => webPage(create(WebWorkspacePageSchema, {}), "p")).toThrow(MalformedView);
  });
});

describe("classifyAdoptionRefusal", () => {
  const table: ReadonlyArray<readonly [string, unknown, string]> = [
    ["noTransferAnnounced", { case: "noTransferAnnounced", value: { page: AGENT_PAGE } }, "no-transfer"],
    ["notYetAdopted", { case: "notYetAdopted", value: {} }, "retry"],
    ["unknownWorkspace", { case: "unknownWorkspace", value: {} }, "terminal"],
    [
      "workspaceRefMismatch",
      { case: "workspaceRefMismatch", value: { registryDir: "/x" } },
      "terminal",
    ],
    ["transferringAway", { case: "transferringAway", value: { address: "a:1" } }, "retry"],
    ["participantNotExpected", { case: "participantNotExpected", value: {} }, "retry"],
    ["transferDeferred", { case: "transferDeferred", value: { page: AGENT_PAGE } }, "deferred"],
  ];
  for (const [name, cause, kind] of table) {
    it(`treats ${name} as ${kind}`, () => {
      expect(classifyAdoptionRefusal({ cause } as never).kind).toBe(kind);
    });
  }

  it("carries the registry's dir on a mismatch, so the reader can reconcile", () => {
    const outcome = classifyAdoptionRefusal({
      cause: { case: "workspaceRefMismatch", value: { registryDir: "/elsewhere" } },
    } as never);
    expect(outcome.kind === "terminal" && outcome.detail).toContain("/elsewhere");
  });

  it("refuses an error naming no cause", () => {
    expect(() =>
      classifyAdoptionRefusal(create(AdoptWebWorkspaceErrorSchema, {})),
    ).toThrow(MalformedView);
  });
});

describe("adoptAtBoot", () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  const refusal = (cause: unknown): AdoptWebWorkspaceResponse =>
    create(AdoptWebWorkspaceResponseSchema, {
      result: { case: "error", value: { cause: cause as never } },
    });

  it("resolves adopted on success, naming the page", async () => {
    const { client } = lifecycleClient({});
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    await expect(adoptAtBoot(ctx)).resolves.toEqual({ outcome: "adopted", page: "agent", webappBuild: "testbuild" });
  });

  it("refuses a success naming no webapp build", async () => {
    const { client } = lifecycleClient({
      adopt: () => create(AdoptWebWorkspaceResponseSchema, { result: { case: "success", value: { page: AGENT_PAGE } } }),
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    await expect(adoptAtBoot(ctx)).rejects.toBeInstanceOf(MalformedView);
  });

  it("resolves no-transfer on the ordinary non-handover boot, naming the page", async () => {
    const { client } = lifecycleClient({
      adopt: () => refusal({ case: "noTransferAnnounced", value: { page: THREAD_PAGE } }),
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    await expect(adoptAtBoot(ctx)).resolves.toEqual({ outcome: "no-transfer", page: "thread" });
  });

  it("refuses an answer that names no page", async () => {
    const { client } = lifecycleClient({
      adopt: () => create(AdoptWebWorkspaceResponseSchema, { result: { case: "success", value: {} } }),
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    await expect(adoptAtBoot(ctx)).rejects.toBeInstanceOf(MalformedView);
  });

  it("resolves deferred, naming the page and calling the verb once, when the incumbent kept the workspace", async () => {
    // ARRANGE
    const { client, state } = lifecycleClient({
      adopt: () => refusal({ case: "transferDeferred", value: { page: THREAD_PAGE } }),
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());

    // ACT
    const outcome = await adoptAtBoot(ctx);

    // ASSERT
    expect(outcome).toEqual({ outcome: "deferred", page: "thread" });
    expect(state.adoptCalls).toBe(1);
  });

  it("retries a transferring_away answer until the successor adopts", async () => {
    // ARRANGE
    let calls = 0;
    const { client, state } = lifecycleClient({
      adopt: () => {
        calls += 1;
        return calls === 1
          ? refusal({ case: "transferringAway", value: { address: "127.0.0.1:2" } })
          : create(AdoptWebWorkspaceResponseSchema, {
              result: { case: "success", value: { page: AGENT_PAGE, webappBuild: "testbuild" } },
            });
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const promise = adoptAtBoot(ctx, { initialMs: 250, maxMs: 5000, budgetMs: 60_000 });
    await vi.advanceTimersByTimeAsync(250);
    await vi.advanceTimersByTimeAsync(0);
    // ASSERT
    await expect(promise).resolves.toEqual({ outcome: "adopted", page: "agent", webappBuild: "testbuild" });
    expect(state.adoptCalls).toBe(2);
  });

  it("calls the verb exactly once when it is answered at once", async () => {
    const { client, state } = lifecycleClient({});
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    await adoptAtBoot(ctx);
    expect(state.adoptCalls).toBe(1);
  });

  it("retries not_yet_adopted with backoff until the rendezvous completes", async () => {
    // ARRANGE
    let calls = 0;
    const { client } = lifecycleClient({
      adopt: () => {
        calls += 1;
        return calls < 3
          ? refusal({ case: "notYetAdopted", value: {} })
          : create(AdoptWebWorkspaceResponseSchema, { result: { case: "success", value: { page: AGENT_PAGE, webappBuild: "testbuild" } } });
      },
    });
    const ticker = fakeTicker();
    const ctx = lifecycleContext(client, new RecordingSink(), ticker);
    // ACT
    const promise = adoptAtBoot(ctx, { initialMs: 250, maxMs: 5000, budgetMs: 60_000 });
    await vi.advanceTimersByTimeAsync(250);
    await vi.advanceTimersByTimeAsync(500);
    await vi.advanceTimersByTimeAsync(0);
    // ASSERT
    await expect(promise).resolves.toEqual({ outcome: "adopted", page: "agent", webappBuild: "testbuild" });
    expect(calls).toBe(3);
  });

  it("waits out a transfer it is not part of, then is adopted", async () => {
    // ARRANGE
    let calls = 0;
    const { client } = lifecycleClient({
      adopt: () => {
        calls += 1;
        return calls < 3
          ? refusal({ case: "participantNotExpected", value: {} })
          : create(AdoptWebWorkspaceResponseSchema, { result: { case: "success", value: { page: AGENT_PAGE, webappBuild: "testbuild" } } });
      },
    });
    const sink = new RecordingSink();
    const ctx = lifecycleContext(client, sink, fakeTicker());
    // ACT
    const promise = adoptAtBoot(ctx, { initialMs: 250, maxMs: 5000, budgetMs: 60_000 });
    await vi.advanceTimersByTimeAsync(250);
    await vi.advanceTimersByTimeAsync(500);
    await vi.advanceTimersByTimeAsync(0);
    // ASSERT
    await expect(promise).resolves.toEqual({ outcome: "adopted", page: "agent", webappBuild: "testbuild" });
    expect([calls, sink.reported.length]).toEqual([3, 0]);
  });

  it("gives up once the budget is spent, so a boot cannot hang forever", async () => {
    // ARRANGE
    const { client } = lifecycleClient({
      adopt: () => refusal({ case: "notYetAdopted", value: {} }),
    });
    const ticker = fakeTicker();
    const ctx = lifecycleContext(client, new RecordingSink(), ticker);
    // ACT
    const promise = adoptAtBoot(ctx, { initialMs: 250, maxMs: 250, budgetMs: 500 });
    const settled = promise.catch((err: unknown) => err);
    for (let i = 0; i < 10; i += 1) {
      ticker.set(ticker.now() + 250);
      await vi.advanceTimersByTimeAsync(250);
    }
    // ASSERT
    await expect(settled).resolves.toBeInstanceOf(AdoptionFailed);
  });

  const terminal: ReadonlyArray<readonly [string, unknown]> = [
    ["unknownWorkspace", { case: "unknownWorkspace", value: {} }],
    ["workspaceRefMismatch", { case: "workspaceRefMismatch", value: { registryDir: "/x" } }],
  ];
  for (const [name, cause] of terminal) {
    it(`fails the boot on ${name}, naming the arm`, async () => {
      const { client } = lifecycleClient({ adopt: () => refusal(cause) });
      const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
      const err = await adoptAtBoot(ctx).catch((e: unknown) => e);
      expect((err as AdoptionFailed).arm).toBe(name);
    });
  }

  it("reports the refusal through the failure sink exactly once", async () => {
    const sink = new RecordingSink();
    const { client } = lifecycleClient({
      adopt: () => refusal({ case: "unknownWorkspace", value: {} }),
    });
    const ctx = lifecycleContext(client, sink, fakeTicker());
    await adoptAtBoot(ctx).catch(() => undefined);
    expect(sink.reported.map((k) => k.kind.case)).toEqual(["controlPlaneFailed"]);
  });

  it("fails the boot on a transport failure rather than waiting on nothing", async () => {
    const transport = createRouterTransport(({ service }) => {
      service(Zettel, {
        adoptWebWorkspace: () => {
          throw new ConnectError("no route", Code.Unavailable);
        },
      });
    });
    const ctx = testAppContext({
      client: createZettelClient(transport),
      workspace: WORKSPACE,
      ticker: fakeTicker(),
      failures: new RecordingSink(),
      composerEnabled: false,
    });
    const err = await adoptAtBoot(ctx).catch((e: unknown) => e);
    expect((err as AdoptionFailed).arm).toBe("transport");
  });

  it("refuses a response whose result oneof is unset", async () => {
    const { client } = lifecycleClient({
      adopt: () => create(AdoptWebWorkspaceResponseSchema, {}),
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    await expect(adoptAtBoot(ctx)).rejects.toThrow(MalformedView);
  });
});

// ---------------------------------------------------------------------------
// THE ARMS A NEWER DAEMON COULD SET. The generated oneof cannot carry an arm
// this build has no descriptor for, so these reach the words directly with the
// shape a future schema would produce.
// ---------------------------------------------------------------------------

describe("the unknown arm", () => {
  it("refuses a shutdown cause this build cannot word", () => {
    // ARRANGE / ACT / ASSERT
    expect(() =>
      shutdownCauseText({ kind: { case: "quantumRollout", value: {} } } as never),
    ).toThrow(/arm 'quantumRollout' is not one this build can draw/);
  });

  it("refuses a drain reason this build cannot word", () => {
    expect(() =>
      drainReasonText({ kind: { case: "diskSwap", value: {} } } as never, "DrainReason"),
    ).toThrow(/arm 'diskSwap' is not one this build can draw/);
  });

  it("refuses an adoption refusal cause this build cannot classify", () => {
    expect(() =>
      classifyAdoptionRefusal({ cause: { case: "quarantined", value: {} } } as never),
    ).toThrow(/arm 'quarantined' is not one this build can draw/);
  });
});

// ---------------------------------------------------------------------------

describe("announceShutdown", () => {
  /** Announce ANNOUNCEMENT on a page reporting to SINK; answers the restart raised. */
  function announce(announcement: DaemonShutdownAnnounced, sink: FailureSink = new RecordingSink()): RestartStanding {
    const restart = createRestartStanding();
    announceShutdown(restartContext(sink), createRestartNotices(restart), announcement);
    return restart;
  }

  const causeless = (): DaemonShutdownAnnounced =>
    create(DaemonShutdownAnnouncedSchema, { expectedOutageMs: 8000n, mintedAtMs: BigInt(NOW) });

  it("still raises the restarting notice when the sink cannot mute the outage", () => {
    // ACT: the mute is a nicety; the notice is the contract.
    const restart = announce(shutdown(ROLLOUT), recordingFailures() satisfies RecordingFailures);
    // ASSERT
    expect(restart.current()).toEqual({ arm: "restarting", cause: "selfMergeRollout", words: "rollout", atMs: NOW + 8000 });
  });

  it("refuses an announcement carrying no cause rather than raising a bare notice", () => {
    expect(() => announce(causeless())).toThrow(MalformedView);
  });

  it("mutes the window before it raises, so a causeless one still mutes", () => {
    // ARRANGE
    const sink = new RecordingSink();
    // ACT
    expect(() => announce(causeless(), sink)).toThrow(MalformedView);
    // ASSERT
    expect(sink.suppressed).toEqual([["daemonUnreachable", NOW + 8000]]);
  });

  it("raises nothing for a deploy's handover, which the strip's deploy line shows", () => {
    expect(announce(shutdown(ROLLOUT, "127.0.0.1:9")).current()).toBeNull();
  });

  it("still mutes the expected unreachable failure for a deploy's handover", () => {
    // ARRANGE
    const sink = new RecordingSink();
    // ACT
    announce(shutdown(ROLLOUT, "127.0.0.1:9"), sink);
    // ASSERT
    expect(sink.suppressed).toEqual([["daemonUnreachable", NOW + 8000]]);
  });

  it("raises the notice for an unplanned restart", () => {
    const restart = announce(shutdown({ case: "immediate", value: { reason: reason("maintenance") } }));
    expect(restart.current()?.cause).toBe("immediate");
  });
});

describe("isDeployShutdown", () => {
  it.each([
    ["a rollout with a successor", ROLLOUT, "127.0.0.1:9", true],
    ["a rollout with no successor", ROLLOUT, undefined, false],
    ["an immediate stop for a deploy", { case: "immediate", value: { reason: reason("deploy") } }, undefined, true],
    ["a scheduled drain for a deploy", { case: "scheduledDrain", value: { reason: reason("deploy") } }, undefined, true],
    ["a scheduled drain for maintenance", { case: "scheduledDrain", value: { reason: reason("maintenance") } }, undefined, false],
  ])("answers %s", (_name, cause, address, want) => {
    expect(isDeployShutdown(shutdown(cause, address))).toBe(want);
  });
});

describe("startLifecycle: the daemon answering again", () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  it("takes the restarting notice down when the bounced daemon stream reopens", async () => {
    // ARRANGE: run 1 announces the outage and then ends, which is the bounce;
    // run 2 is the successor answering, and that is what ends the outage.
    const restart = createRestartStanding();
    let runs = 0;
    const transport = createRouterTransport(({ service }) => {
      service(Zettel, {
        watchWebWorkspace: async function* () {
          await new Promise<never>(() => undefined);
        },
        watchDaemon: async function* () {
          runs += 1;
          if (runs === 1) {
            yield create(WatchDaemonResponseSchema, {
              push: {
                case: "shutdownAnnounced",
                value: announced({
                  cause: { kind: { case: "selfMergeRollout", value: {} } },
                  outageMs: 8000,
                  mintedAtMs: NOW,
                }),
              },
            });
            return;
          }
          yield create(WatchDaemonResponseSchema, { push: { case: "drainCancelled", value: {} } });
          await new Promise<never>(() => undefined);
        },
      });
    });
    const ctx = lifecycleContext(
      createZettelClient(transport),
      new RecordingSink(),
      fakeTicker(),
    );
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    expect(restart.current()?.arm).toBe("restarting");
    // ACT: wait out the reopen backoff.
    await vi.advanceTimersByTimeAsync(300);
    await settle();
    // ASSERT
    expect(restart.current()).toBeNull();
    handle.dispose();
  });
});

// ---------------------------------------------------------------------------
// THE PAGE'S LOG IDENTITY (landing 15). A browser has no durable sink, so the
// daemon writes this page's records — and a record that names no session can be
// joined to a workspace and no further.
// ---------------------------------------------------------------------------

function identityPush(zettelSessionId: string, claudeSessionId = "") {
  return create(WebWorkspaceSessionIdentitySchema, { zettelSessionId, claudeSessionId });
}

describe("bindSessionIdentity", () => {
  it("records the identity lifecycle edge at the default info threshold", async () => {
    // ARRANGE
    const h = captureLogRecords();
    // ACT
    bindSessionIdentity(identityPush("sess-1"));
    // ASSERT
    const record = recordFor(await forwardedRecords(h), "lifecycle.session_identity");
    expect(record.level.case).toBe("info");
  });

  it("stamps the session on a record logged after the frame", async () => {
    // ARRANGE
    const h = captureLogRecords();
    // ACT
    bindSessionIdentity(identityPush("sess-1"));
    log.info("after", { operation: "test.after" });
    // ASSERT
    const records = await forwardedRecords(h);
    const after = recordFor(records, "test.after");
    expect(after.context).toMatchObject({ zettel_session_id: "sess-1" });
  });

  it("stamps the vendor conversation the same frame named", async () => {
    // ARRANGE
    const h = captureLogRecords();
    // ACT
    bindSessionIdentity(identityPush("sess-1", "claude-1"));
    log.info("after", { operation: "test.after" });
    // ASSERT
    const records = await forwardedRecords(h);
    const after = recordFor(records, "test.after");
    expect(after.context).toMatchObject({ claude_session_id: "claude-1" });
  });

  it("leaves a record forwarded before the frame unattributed", async () => {
    // ARRANGE
    const h = captureLogRecords();
    // ACT: the record is forwarded while nothing is bound.
    log.info("before", { operation: "test.before" });
    const records = await forwardedRecords(h);
    // ASSERT
    const before = recordFor(records, "test.before");
    expect(before.context).not.toHaveProperty("zettel_session_id");
  });

  it("rebinds when a rotation mints a new session", async () => {
    // ARRANGE
    const h = captureLogRecords();
    bindSessionIdentity(identityPush("sess-1"));
    // ACT
    bindSessionIdentity(identityPush("sess-2"));
    log.info("after the rotation", { operation: "test.rotated" });
    // ASSERT
    const records = await forwardedRecords(h);
    const rotated = recordFor(records, "test.rotated");
    expect(rotated.context).toMatchObject({ zettel_session_id: "sess-2" });
  });

  it("drops the identity when the frame names none, rather than keeping the retired one", async () => {
    // ARRANGE
    const h = captureLogRecords();
    bindSessionIdentity(identityPush("sess-1"));
    // ACT: the workspace's session went away.
    bindSessionIdentity(identityPush(""));
    log.info("after the session went away", { operation: "test.sessionless" });
    // ASSERT
    const records = await forwardedRecords(h);
    const sessionless = recordFor(records, "test.sessionless");
    expect(sessionless.context).not.toHaveProperty("zettel_session_id");
  });
});

describe("startLifecycle: the session identity", () => {
  beforeEach(() => {
    vi.useFakeTimers();
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  it("binds the identity the link stream's opening push named", async () => {
    // ARRANGE
    const h = captureLogRecords();
    const restart = createRestartStanding();
    const { client } = lifecycleClient({
      web: async function* () {
        yield {
          push: {
            case: "sessionIdentity",
            value: { zettelSessionId: "sess-1", claudeSessionId: "claude-1" },
          },
        };
      },
    });
    const ctx = lifecycleContext(client, new RecordingSink(), fakeTicker());
    // ACT
    const handle = startLifecycle(ctx, lifecycleDeps(restart));
    await settle();
    log.info("after the push", { operation: "test.after-push" });
    // ASSERT
    h.logger.flush();
    await settle();
    const after = recordFor(h.sent, "test.after-push");
    expect(after.context).toMatchObject({ zettel_session_id: "sess-1" });
    handle.dispose();
  });
});
