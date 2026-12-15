import { afterEach, describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import { Code, ConnectError, createRouterTransport } from "@connectrpc/connect";
import { AgentRepl } from "../../../proto/gen/ts/agentrepl/v1/service_pb";
import {
  OpenExternalResponseSchema,
  type OpenExternalResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_open_external_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { ForwardingLogger, setLogger } from "../../src/log.js";
import { createAgentReplClient } from "../../src/rpc/client.js";
import { MalformedView } from "../../src/rpc/malformed.js";
import { SUCCESSOR_HEADER, registerWorkspaceMoved } from "../../src/rpc/moved.js";
import { WITHHELD_HEADER } from "../../src/rpc/withheld.js";
import {
  clearClientFailures,
  reportClientFailure,
  standingClientFailure,
} from "../../src/rpc/link.js";
import {
  QUIESCED_HEADER,
  QUIESCED_MESSAGE,
  callUnary,
  isPlannedRefusal,
  isQuiescedRefusal,
  type UnaryContext,
} from "../../src/rpc/unary.js";
import { beginPage, endPage } from "../../src/page-teardown.js";
import { createTicker } from "../../src/clock.js";
import type { AppContext } from "../../src/rpc/context.js";
import { testAppContext } from "./app-context.js";
import { settledByNextTask } from "../settled.js";
import type { FailureSink } from "../../src/failure/sink.js";

/** A sink that holds nothing back: no outage has been announced. */
const NO_ANNOUNCED_OUTAGE: FailureSink = { report: () => {}, retract: () => {}, suppressing: () => false };

/** No in-place adoption is held: a call waits for nothing. */
const NOT_ADOPTING = (): Promise<void> => Promise.resolve();

/** A sink inside a daemon's announced outage. */
const ANNOUNCED_OUTAGE: FailureSink = { report: () => {}, retract: () => {}, suppressing: (arm) => arm === "daemonUnreachable" };

const WORKSPACE = create(WorkspaceRefSchema, { id: "ws-1", dir: "/w" });
const UNKNOWN = [{ no: 999, wireType: 0, data: new Uint8Array([1]) }];

/** A context whose client answers OpenExternal with whatever ANSWER builds. */
function ctxAnswering(answer: () => OpenExternalResponse): UnaryContext {
  const transport = createRouterTransport(({ service }) => {
    service(AgentRepl, { openExternal: () => answer() });
  });
  return { client: createAgentReplClient(transport), isQuiesced: () => false, failures: NO_ANNOUNCED_OUTAGE, isAdopting: () => false, awaitAdopted: NOT_ADOPTING };
}

/** A context whose client throws THROWN from OpenExternal. */
function ctxThrowing(thrown: unknown): UnaryContext {
  const transport = createRouterTransport(({ service }) => {
    service(AgentRepl, {
      openExternal: () => {
        throw thrown;
      },
    });
  });
  return { client: createAgentReplClient(transport), isQuiesced: () => false, failures: NO_ANNOUNCED_OUTAGE, isAdopting: () => false, awaitAdopted: NOT_ADOPTING };
}

const call = (ctx: UnaryContext): Promise<OpenExternalResponse> =>
  callUnary(
    ctx,
    "OpenExternal",
    (client) => client.openExternal({ workspace: WORKSPACE, url: "https://example.test" }),
    OpenExternalResponseSchema,
  );

/** Capture the records the canonical logger emits during ACT. */
function captureLog(): Array<[string, string]> {
  const lines: Array<[string, string]> = [];
  setLogger(
    new ForwardingLogger(
      async () => "accepted",
      (level, line) => lines.push([level, line]),
      {},
      "debug",
    ),
  );
  return lines;
}

describe("callUnary", () => {
  it("returns the response on a success arm", async () => {
    const ctx = ctxAnswering(() =>
      create(OpenExternalResponseSchema, { result: { case: "success", value: {} } }),
    );
    const response = await call(ctx);
    expect(response.result.case).toBe("success");
  });

  it("RETURNS an error arm rather than throwing, because a refusal is an answer", async () => {
    const ctx = ctxAnswering(() =>
      create(OpenExternalResponseSchema, { result: { case: "error", value: {} } }),
    );
    const response = await call(ctx);
    expect(response.result.case).toBe("error");
  });

  it("refuses a response whose result oneof is unset", async () => {
    const ctx = ctxAnswering(() => create(OpenExternalResponseSchema, {}));
    await expect(call(ctx)).rejects.toBeInstanceOf(MalformedView);
  });

  it("names the unset oneof's path in the refusal", async () => {
    const ctx = ctxAnswering(() => create(OpenExternalResponseSchema, {}));
    await expect(call(ctx)).rejects.toMatchObject({ path: "OpenExternalResponse.result" });
  });

  it("refuses a response carrying a field this build has no descriptor for", async () => {
    const ctx = ctxAnswering(() => {
      const response = create(OpenExternalResponseSchema, {
        result: { case: "success", value: {} },
      });
      response.$unknown = UNKNOWN;
      return response;
    });
    await expect(call(ctx)).rejects.toBeInstanceOf(MalformedView);
  });

  it("rethrows a transport failure as a ConnectError", async () => {
    const ctx = ctxThrowing(new ConnectError("the daemon is down", Code.Unavailable));
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);
  });

  it("converts a plain throw into a ConnectError, so callers catch one type", async () => {
    const ctx = ctxThrowing(new Error("socket hang up"));
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);
  });

  it("logs the call at debug before issuing it", async () => {
    const lines = captureLog();
    const ctx = ctxAnswering(() =>
      create(OpenExternalResponseSchema, { result: { case: "success", value: {} } }),
    );
    await call(ctx);
    expect(lines.some(([, line]) => line.includes("rpc.unary-call"))).toBe(true);
  });

  it("logs the outcome ARM, not merely that the call returned", async () => {
    const lines = captureLog();
    const ctx = ctxAnswering(() =>
      create(OpenExternalResponseSchema, { result: { case: "error", value: {} } }),
    );
    await call(ctx);
    const answered = lines.find(([, line]) => line.includes("rpc.unary-answered"));
    expect(answered?.[1]).toContain('"outcome":"error"');
  });

  it("logs a transport failure at error, exactly once, by this layer", async () => {
    const lines = captureLog();
    const ctx = ctxThrowing(new ConnectError("gone", Code.Unavailable));
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);
    const errors = lines.filter(([level, line]) => level === "error" && line.includes("rpc.unary-transport-failure"));
    expect(errors).toHaveLength(1);
  });

  it("records a transport failure inside an announced outage at info, never at error", async () => {
    const lines = captureLog();
    const ctx = { ...ctxThrowing(new ConnectError("transferring_away", Code.FailedPrecondition)), failures: ANNOUNCED_OUTAGE };
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);
    const ofCall = lines.filter(([, line]) => line.includes("rpc.unary-failed-announced") || line.includes("rpc.unary-transport-failure"));
    expect(ofCall.map(([level, line]) => [level, line.includes("rpc.unary-failed-announced")])).toEqual([["info", true]]);
  });

  it("does not log an outcome for a call that never answered", async () => {
    const lines = captureLog();
    const ctx = ctxThrowing(new ConnectError("gone", Code.Unavailable));
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);
    expect(lines.some(([, line]) => line.includes("rpc.unary-answered"))).toBe(false);
  });
});

describe("callUnary when the page has ended", () => {
  afterEach(() => beginPage());

  it("never settles a call the page's end cut off", async () => {
    // Arrange
    const ctx = ctxThrowing(new ConnectError("the page was unloaded", Code.Canceled));
    endPage();
    // Act
    const settled = await settledByNextTask(call(ctx));
    // Assert
    expect(settled).toBe(false);
  });

  it("files no transport failure and tells the footer nothing", async () => {
    // Arrange
    const lines = captureLog();
    const ctx = ctxThrowing(new ConnectError("the page was unloaded", Code.Canceled));
    endPage();
    // Act
    await settledByNextTask(call(ctx));
    // Assert
    expect([lines.some(([, line]) => line.includes("rpc.unary-transport-failure")), standingClientFailure()]).toEqual([
      false,
      null,
    ]);
  });
});

describe("the quiet window", () => {
  it("refuses the call locally rather than sending it", async () => {
    // ARRANGE
    let sent = 0;
    const transport = createRouterTransport(({ service }) => {
      service(AgentRepl, {
        openExternal: () => {
          sent += 1;
          return create(OpenExternalResponseSchema, { result: { case: "success", value: {} } });
        },
      });
    });
    const ctx: UnaryContext = {
      client: createAgentReplClient(transport),
      isQuiesced: () => true,
      failures: NO_ANNOUNCED_OUTAGE,
      isAdopting: () => false, awaitAdopted: NOT_ADOPTING,
    };
    // ACT
    await expect(call(ctx)).rejects.toThrow(QUIESCED_MESSAGE);
    // ASSERT
    expect(sent).toBe(0);
  });

  it("refuses with Unavailable, so a call site draws its ordinary refusal", async () => {
    // ARRANGE
    const ctx: UnaryContext = { ...ctxAnswering(() => create(OpenExternalResponseSchema, {})), isQuiesced: () => true };
    // ACT
    const err = await call(ctx).catch((e: unknown) => e);
    // ASSERT
    expect(ConnectError.from(err).code).toBe(Code.Unavailable);
  });

  it("sends normally once the page is no longer quiet", async () => {
    // ARRANGE
    let quiet = true;
    const base = ctxAnswering(() =>
      create(OpenExternalResponseSchema, { result: { case: "success", value: {} } }),
    );
    const ctx: UnaryContext = { client: base.client, isQuiesced: () => quiet, failures: NO_ANNOUNCED_OUTAGE, isAdopting: () => false, awaitAdopted: NOT_ADOPTING };
    // ACT
    quiet = false;
    const response = await call(ctx);
    // ASSERT
    expect(response.result.case).toBe("success");
  });
});

describe("callUnary behind the page's in-place adoption", () => {
  /**
   * A real page context whose daemon answers OpenExternal with a success,
   * and the number of times the daemon was asked.
   */
  function adoptingPage(): { ctx: AppContext; sent: () => number } {
    let sent = 0;
    const transport = createRouterTransport(({ service }) => {
      service(AgentRepl, {
        openExternal: () => {
          sent += 1;
          return create(OpenExternalResponseSchema, { result: { case: "success", value: {} } });
        },
      });
    });
    const ctx = testAppContext({
      client: createAgentReplClient(transport),
      workspace: WORKSPACE,
      ticker: createTicker(1000),
      failures: NO_ANNOUNCED_OUTAGE,
      composerEnabled: false,
    });
    return { ctx, sent: () => sent };
  }

  it("sends a call made with no adoption held in the same synchronous step", async () => {
    // Arrange
    let sent = 0;
    const ctx: UnaryContext = {
      client: {
        openExternal: () => {
          sent += 1;
          return Promise.resolve(create(OpenExternalResponseSchema, { result: { case: "success", value: {} } }));
        },
      } as unknown as UnaryContext["client"],
      failures: NO_ANNOUNCED_OUTAGE,
      isQuiesced: () => false,
      isAdopting: () => false,
      awaitAdopted: NOT_ADOPTING,
    };

    // Act
    const pending = call(ctx);
    const sentSynchronously = sent;
    await pending;

    // Assert
    expect(sentSynchronously).toBe(1);
  });

  it("holds a call until the adoption settles", async () => {
    // Arrange
    const { ctx, sent } = adoptingPage();
    ctx.holdForAdoption();
    const pending = call(ctx);
    await settledByNextTask(pending);
    const sentWhileHeld = sent();

    // Act
    ctx.adoptionSettled();
    await pending;

    // Assert
    expect([sentWhileHeld, sent()]).toEqual([0, 1]);
  });

  it("sends the adoption call itself while the adoption is held", async () => {
    // Arrange
    const { ctx, sent } = adoptingPage();
    ctx.holdForAdoption();

    // Act
    const response = await callUnary(
      ctx,
      "OpenExternal",
      (client) => client.openExternal({ workspace: WORKSPACE, url: "https://example.test" }),
      OpenExternalResponseSchema,
      { isAdoption: true },
    );

    // Assert
    expect([response.result.case, sent()]).toEqual(["success", 1]);
  });

  it("refuses a held call locally as quiesced when the page went quiet before the adoption settled", async () => {
    // Arrange
    const { ctx, sent } = adoptingPage();
    ctx.holdForAdoption();
    const pending = call(ctx).catch((e: unknown) => e);
    await settledByNextTask(pending);

    // Act
    ctx.quiesce();
    ctx.adoptionSettled();
    const err = await pending;

    // Assert
    expect([isQuiescedRefusal(err), sent()]).toEqual([true, 0]);
  });

  it("records the wait at debug, naming the rpc", async () => {
    // Arrange
    const lines = captureLog();
    const { ctx } = adoptingPage();
    ctx.holdForAdoption();

    // Act
    const pending = call(ctx);
    ctx.adoptionSettled();
    await pending;

    // Assert
    const waits = lines.filter(([, line]) => line.includes("rpc.awaits-adoption"));
    expect(waits.map(([level, line]) => [level, line.includes('"rpc":"OpenExternal"')])).toEqual([["debug", true]]);
  });
});

describe("isQuiescedRefusal", () => {
  it("reads a call refused during the quiet window as quiesced", async () => {
    // Arrange
    const ctx: UnaryContext = { ...ctxAnswering(() => create(OpenExternalResponseSchema, {})), isQuiesced: () => true };
    // Act
    const err = await call(ctx).catch((e: unknown) => e);
    // Assert
    expect(isQuiescedRefusal(err)).toBe(true);
  });

  it("does not read a daemon's own Unavailable with the same words as quiesced", () => {
    // Arrange
    const err = new ConnectError(QUIESCED_MESSAGE, Code.Unavailable);
    // Act, Assert
    expect(isQuiescedRefusal(err)).toBe(false);
  });
});

describe("isPlannedRefusal", () => {
  it.each([
    ["the quiet window", new ConnectError(QUIESCED_MESSAGE, Code.Unavailable, { [QUIESCED_HEADER]: "1" }), true],
    ["a handover to a successor", new ConnectError("transferring_away", Code.FailedPrecondition, { [SUCCESSOR_HEADER]: "/s.sock" }), true],
    ["a call withheld from a workspace not visible", new ConnectError("not_visible", Code.FailedPrecondition, { [WITHHELD_HEADER]: "1" }), true],
    ["a daemon that cannot be reached", new ConnectError("connection refused", Code.Unavailable), false],
    ["a thrown value that is not a ConnectError", new Error("boom"), false],
  ])("says whether %s is planned", (_name, err, planned) => {
    // Act, Assert
    expect(isPlannedRefusal(err)).toBe(planned);
  });
});

describe("the result oneof lookup", () => {
  it("logs a schema that has NO result oneof as answered, rather than refusing it", async () => {
    // ARRANGE: WorkspaceRef carries no `result` oneof, as the login duplex
    // stream's messages do not, so there is no outcome arm to name.
    const lines = captureLog();
    const ctx: UnaryContext = {
      client: createAgentReplClient(createRouterTransport(() => {})),
      isQuiesced: () => false,
      failures: NO_ANNOUNCED_OUTAGE,
      isAdopting: () => false, awaitAdopted: NOT_ADOPTING,
    };
    // ACT
    await callUnary(ctx, "Echo", async () => WORKSPACE, WorkspaceRefSchema);
    // ASSERT
    const answered = lines.find(([, line]) => line.includes("rpc.unary-answered"));
    expect(answered?.[1]).toContain('"outcome":"answered"');
  });
});

describe("callUnary and the client's link verdict", () => {
  afterEach(() => {
    clearClientFailures();
  });

  it("reports a transport failure, naming the rpc and the daemon's account", async () => {
    const ctx = ctxThrowing(new ConnectError("the shim would not start", Code.Internal));
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);
    expect(standingClientFailure()).toEqual({
      kind: "unary_transport",
      substatus: "daemon unreachable",
      activity: "OpenExternal: the shim would not start",
    });
  });

  it("clears a standing verdict when the daemon answers", async () => {
    reportClientFailure("stream_ended", "WatchFooter stream ended (producer_ended)");
    const ctx = ctxAnswering(() =>
      create(OpenExternalResponseSchema, { result: { case: "success", value: {} } }),
    );
    await call(ctx);
    expect(standingClientFailure()).toBeNull();
  });

  it("clears a standing verdict on a REFUSAL too, which the daemon still answered", async () => {
    reportClientFailure("stream_ended", "WatchFooter stream ended (producer_ended)");
    const ctx = ctxAnswering(() =>
      create(OpenExternalResponseSchema, { result: { case: "error", value: {} } }),
    );
    await call(ctx);
    expect(standingClientFailure()).toBeNull();
  });

  it("reports nothing for a call refused locally by a quiesced page", async () => {
    const ctx: UnaryContext = {
      ...ctxAnswering(() => create(OpenExternalResponseSchema, {})),
      isQuiesced: () => true,
    };
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);
    expect(standingClientFailure()).toBeNull();
  });

  it("records a call refused locally by a quiesced page at info", async () => {
    // Arrange
    const lines = captureLog();
    const ctx: UnaryContext = {
      ...ctxAnswering(() => create(OpenExternalResponseSchema, {})),
      isQuiesced: () => true,
    };

    // Act
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);

    // Assert
    expect(lines.filter(([, line]) => line.includes("rpc.unary-quiesced")).map(([level]) => level)).toEqual(["info"]);
  });
});

describe("callUnary when the call was withheld from a workspace that is not visible", () => {
  const withheld = (): ConnectError =>
    new ConnectError("not_visible", Code.FailedPrecondition, { [WITHHELD_HEADER]: "1" });

  it("records the refusal at info, never as a transport failure", async () => {
    // Arrange
    const lines = captureLog();
    const ctx = ctxThrowing(withheld());

    // Act
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);

    // Assert
    const ofCall = lines.filter(([, line]) => line.includes("rpc.unary-withheld") || line.includes("rpc.unary-transport-failure"));
    expect(ofCall.map(([level]) => level)).toEqual(["info"]);
  });

  it("files no client failure for the footer", async () => {
    // Arrange
    clearClientFailures();
    const ctx = ctxThrowing(withheld());

    // Act
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);

    // Assert
    expect(standingClientFailure()).toBeNull();
  });
});

describe("callUnary when the workspace was handed to a successor", () => {
  const handedAway = (): ConnectError =>
    new ConnectError("transferring_away", Code.FailedPrecondition, { [SUCCESSOR_HEADER]: "/sock/successor.sock" });

  it("raises the move notice naming the successor", async () => {
    // Arrange
    const seen: string[] = [];
    const uninstall = registerWorkspaceMoved((address) => seen.push(address));
    const ctx = ctxThrowing(handedAway());

    // Act
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);
    uninstall();

    // Assert
    expect(seen).toEqual(["/sock/successor.sock"]);
  });

  it("records the refusal at info, never as a transport failure", async () => {
    // Arrange
    const lines = captureLog();
    const uninstall = registerWorkspaceMoved(() => undefined);
    const ctx = ctxThrowing(handedAway());

    // Act
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);
    uninstall();

    // Assert
    const ofCall = lines.filter(([, line]) => line.includes("rpc.unary-handed-away") || line.includes("rpc.unary-transport-failure"));
    expect(ofCall.map(([level]) => level)).toEqual(["info"]);
  });

  it("files no client failure for the footer", async () => {
    // Arrange
    clearClientFailures();
    const uninstall = registerWorkspaceMoved(() => undefined);
    const ctx = ctxThrowing(handedAway());

    // Act
    await expect(call(ctx)).rejects.toBeInstanceOf(ConnectError);
    uninstall();

    // Assert
    expect(standingClientFailure()).toBeNull();
  });
});

describe("callUnary when its caller cancelled the call", () => {
  afterEach(() => {
    clearClientFailures();
  });

  /** An OpenExternal made under SIGNAL. */
  const callUnder = (ctx: UnaryContext, signal: AbortSignal): Promise<OpenExternalResponse> =>
    callUnary(
      ctx,
      "OpenExternal",
      (client, send) => client.openExternal({ workspace: WORKSPACE, url: "https://example.test" }, send),
      OpenExternalResponseSchema,
      { signal },
    );

  it("hands the caller's signal to the call it sends", async () => {
    // Arrange
    const controller = new AbortController();
    let handed: AbortSignal | undefined;
    const ctx = ctxAnswering(() => create(OpenExternalResponseSchema, { result: { case: "success", value: {} } }));

    // Act
    await callUnary(
      ctx,
      "OpenExternal",
      (client, send) => {
        handed = send.signal;
        return client.openExternal({ workspace: WORKSPACE, url: "https://example.test" }, send);
      },
      OpenExternalResponseSchema,
      { signal: controller.signal },
    );

    // Assert
    expect(handed).toBe(controller.signal);
  });

  it("records the cancel at debug, never as a transport failure", async () => {
    // Arrange
    const lines = captureLog();
    const controller = new AbortController();
    controller.abort();
    const ctx = ctxThrowing(new ConnectError("The operation was aborted.", Code.Canceled));

    // Act
    await expect(callUnder(ctx, controller.signal)).rejects.toBeInstanceOf(ConnectError);

    // Assert
    const ofCall = lines.filter(([, line]) => line.includes("rpc.unary-cancelled") || line.includes("rpc.unary-transport-failure"));
    expect(ofCall.map(([level, line]) => [level, line.includes("rpc.unary-cancelled")])).toEqual([["debug", true]]);
  });

  it("files no client failure for the footer", async () => {
    // Arrange
    const controller = new AbortController();
    controller.abort();
    const ctx = ctxThrowing(new ConnectError("The operation was aborted.", Code.Canceled));

    // Act
    await expect(callUnder(ctx, controller.signal)).rejects.toBeInstanceOf(ConnectError);

    // Assert
    expect(standingClientFailure()).toBeNull();
  });

  it("rethrows the cancelled call's ConnectError to the caller", async () => {
    // Arrange
    const controller = new AbortController();
    controller.abort();
    const ctx = ctxThrowing(new ConnectError("The operation was aborted.", Code.Canceled));

    // Act
    const err = await callUnder(ctx, controller.signal).catch((e: unknown) => e);

    // Assert
    expect([err instanceof ConnectError, (err as ConnectError).code]).toEqual([true, Code.Canceled]);
  });

  it("still logs a failure at error when the caller's signal never aborted", async () => {
    // Arrange
    const lines = captureLog();
    const controller = new AbortController();
    const ctx = ctxThrowing(new ConnectError("The operation was aborted.", Code.Canceled));

    // Act
    await expect(callUnder(ctx, controller.signal)).rejects.toBeInstanceOf(ConnectError);

    // Assert
    const errors = lines.filter(([level, line]) => level === "error" && line.includes("rpc.unary-transport-failure"));
    expect(errors).toHaveLength(1);
  });

  it("waits on the adoption under the caller's signal, so a cancel releases the wait", async () => {
    // Arrange
    let waitedOn: AbortSignal | undefined;
    const controller = new AbortController();
    const ctx: UnaryContext = {
      ...ctxAnswering(() => create(OpenExternalResponseSchema, { result: { case: "success", value: {} } })),
      isAdopting: () => true,
      awaitAdopted: (signal) => {
        waitedOn = signal;
        return Promise.resolve();
      },
    };

    // Act
    await callUnder(ctx, controller.signal);

    // Assert
    expect(waitedOn).toBe(controller.signal);
  });
});
