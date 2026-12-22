/**
 * Letting go of a running session: which instant it happens at, and that every
 * refusal leaves the session as it was. What the session copies and what blocks
 * it are the session suite's; here each is a value the case sets.
 */
import { describe, expect, it } from "vitest";
import { controlBlocker, SessionDetach, type DetachHost } from "../../src/engine/detach.js";
import { settleable } from "../../src/engine/settleable.js";
import { logRecordsSince, logSinkMark } from "../log-records.js";
import { ScriptedHeldChild } from "./scripted-held-child.js";

const REF = { socket: "/run/s", exitFile: "/run/x", stderrFile: "/run/e", stderrRead: 0, holderPid: 7 };

interface Stage {
  readonly detach: SessionDetach;
  readonly child: ScriptedHeldChild;
  /** What the detach asked of the session, in order. */
  readonly did: string[];
}

function stage(over: Partial<DetachHost> = {}, options: { boundMs?: number; readsBarrier?: boolean } = {}): Stage {
  const did: string[] = [];
  const child = new ScriptedHeldChild(REF, (token) => {
    if (options.readsBarrier !== false) detach.barrierRead(token);
  });
  const detach: SessionDetach = new SessionDetach(
    {
      refuses: () => undefined,
      blocker: () => undefined,
      child: () => child,
      copy: () => {
        did.push("copy");
        return Buffer.from("state");
      },
      flush: () => {
        did.push("flush");
        return Promise.resolve(0);
      },
      write: (shape, copy, cut) => {
        did.push(`write ${shape} ${copy.toString()} ${Buffer.from(cut.undelivered).toString()}`);
        return "/state/one.carry";
      },
      letGo: () => {
        did.push("letGo");
        return Promise.resolve();
      },
      ...over,
    },
    options.boundMs,
  );
  return { detach, child, did };
}

/** The first error or warning a detach logged since MARK. */
function complaint(mark: number): string | undefined {
  return logRecordsSince(mark).find((record) => record.level === "error")?.message;
}

describe("a detach that succeeds", () => {
  it("copies, flushes, cuts, writes and lets go, in that order", async () => {
    const { detach, child, did } = stage();
    expect(await detach.detach("v1", "v1")).toEqual({ kind: "detached", carryPath: "/state/one.carry" });
    expect(did).toEqual(["copy", "flush", "write v1 state left", "letGo"]);
    expect(child.asked).toEqual(["hold", "cut"]);
    expect(detach.detached).toBe(true);
  });

  it("logs how long each step held the session", async () => {
    const mark = logSinkMark();
    const { detach } = stage();
    await detach.detach("v1", "v1");
    const said = logRecordsSince(mark).find((record) => record.message.startsWith("let the session go"));
    expect(Object.keys(said?.context ?? {})).toEqual(
      expect.arrayContaining(["searched_ms", "copy_ms", "flush_ms", "cut_ms", "write_ms", "let_go_ms", "held_ms", "state_bytes"]),
    );
  });

  it("waits for what is in progress and then takes the first instant without it", async () => {
    let looks = 0;
    const { detach, did } = stage({ blocker: () => (++looks < 3 ? "a hook runs" : undefined) });
    expect((await detach.detach("v1", "v1")).kind).toBe("detached");
    expect(did[0]).toBe("copy");
  });

  it("delivers again when something began while the barrier was read", async () => {
    let looks = 0;
    const { detach, child } = stage({ blocker: () => (++looks === 2 ? "a hook runs" : undefined) });
    expect((await detach.detach("v1", "v1")).kind).toBe("detached");
    expect(child.asked).toEqual(["hold", "release", "hold", "cut"]);
  });

  it("refuses a second detach, since the session is gone", async () => {
    const { detach } = stage();
    await detach.detach("v1", "v1");
    expect((await detach.detach("v1", "v1")).kind).toBe("no_session");
  });
});

describe("a detach refused before anything is held", () => {
  it.each([
    { name: "no session is open", over: { refuses: () => "no_session" as const }, successor: "v1", own: "v1", want: "no_session" },
    { name: "the successor reads another shape", over: {}, successor: "v2", own: "v1", want: "shape_differs" },
    { name: "this build writes no shape", over: {}, successor: "v1", own: undefined, want: "shape_differs" },
    { name: "neither build has a shape", over: {}, successor: "", own: undefined, want: "shape_differs" },
    { name: "the child is not held", over: { child: () => undefined }, successor: "v1", own: "v1", want: "handoff_failed" },
  ])("answers $want when $name", async ({ over, successor, own, want }) => {
    const { detach, child, did } = stage(over);
    expect((await detach.detach(successor, own)).kind).toBe(want);
    expect([child.asked, did]).toEqual([[], []]);
    expect(detach.detached).toBe(false);
  });

  it("logs that the child is not held", async () => {
    const mark = logSinkMark();
    await stage({ child: () => undefined }).detach.detach("v1", "v1");
    expect(complaint(mark)).toBe("cannot detach: the session's vendor child is not held outside this shim");
  });

  it("answers busy to a detach while another runs", async () => {
    const flushed = settleable<number>();
    const { detach } = stage({ flush: () => flushed.promise });
    const first = detach.detach("v1", "v1");
    expect(await detach.detach("v1", "v1")).toEqual({ kind: "busy", detail: "another detach of this session is running" });
    flushed.resolve(0);
    expect((await first).kind).toBe("detached");
  });
});

describe("a detach that finds no instant within its bound", () => {
  it("names what stood in the way", async () => {
    const { detach, child } = stage({ blocker: () => "a hook runs" }, { boundMs: 0 });
    expect(await detach.detach("v1", "v1")).toEqual({ kind: "busy", detail: "a hook runs" });
    expect(child.asked).toEqual([]);
  });

  it("delivers again when the message loop never reads the barrier", async () => {
    const { detach, child, did } = stage({}, { boundMs: 0, readsBarrier: false });
    expect(await detach.detach("v1", "v1")).toEqual({ kind: "busy", detail: "the messages the vendor already sent are still being handled" });
    expect([child.asked, did]).toEqual([["hold", "release"], []]);
  });

  it("can be asked again", async () => {
    let blocked: string | undefined = "a hook runs";
    const { detach } = stage({ blocker: () => blocked }, { boundMs: 0 });
    await detach.detach("v1", "v1");
    blocked = undefined;
    expect((await detach.detach("v1", "v1")).kind).toBe("detached");
  });

  it("ignores a barrier an abandoned hold wrote", async () => {
    const { detach, child } = stage({}, { boundMs: 0, readsBarrier: false });
    await detach.detach("v1", "v1");
    const again = detach.detach("v1", "v1");
    detach.barrierRead("barrier-1");
    expect((await again).kind).toBe("busy");
    expect(child.asked).toEqual(["hold", "release", "hold", "release"]);
  });
});

describe("a step that fails takes back the ones before it", () => {
  it.each([
    {
      name: "the copy",
      over: {
        copy: () => {
          throw new Error("no clone");
        },
      },
      cutFails: undefined,
      asked: ["hold", "release"],
      detail: "the session's state could not be copied: no clone",
      logged: "cannot detach: the session's state could not be copied",
    },
    {
      name: "the flush",
      over: { flush: () => Promise.reject(new Error("no store")) },
      cutFails: undefined,
      asked: ["hold", "release"],
      detail: "no store",
      logged: "the session could not be let go; this shim took it back and serves on",
    },
    {
      name: "a store missing rows",
      over: { flush: () => Promise.resolve(2) },
      cutFails: undefined,
      asked: ["hold", "release"],
      detail: "the store does not have 2 row(s) of the session",
      logged: "the session could not be let go; this shim took it back and serves on",
    },
    {
      name: "the cut",
      over: {},
      cutFails: new Error("no detach"),
      asked: ["hold", "cut", "release"],
      detail: "no detach",
      logged: "the session could not be let go; this shim took it back and serves on",
    },
    {
      name: "the write",
      over: {
        write: () => {
          throw new Error("disk full");
        },
      },
      cutFails: undefined,
      asked: ["hold", "cut", "rejoin", "release"],
      detail: "disk full",
      logged: "the session could not be let go; this shim took it back and serves on",
    },
  ])("$name", async ({ over, cutFails, asked, detail, logged }) => {
    const mark = logSinkMark();
    const { detach, child, did } = stage(over);
    child.cutFails = cutFails;
    expect(await detach.detach("v1", "v1")).toEqual({ kind: "handoff_failed", detail });
    expect(child.asked).toEqual(asked);
    expect(did).not.toContain("letGo");
    expect([detach.detached, detach.served]).toEqual([false, undefined]);
    expect(complaint(mark)).toBe(logged);
  });
});

describe("what a verb waits for", () => {
  it("is nothing while no state is copied", () => {
    expect(stage().detach.served).toBeUndefined();
  });

  it("is the outcome once the state is copied, and it is served when the detach failed", async () => {
    const flushed = settleable<number>();
    const copied = settleable<void>();
    const { detach } = stage({
      flush: () => {
        copied.resolve();
        return flushed.promise;
      },
    });
    const outcome = detach.detach("v1", "v1");
    await copied.promise;
    const served = detach.served;
    expect(served).toBeInstanceOf(Promise);
    flushed.resolve(1);
    await outcome;
    await expect(served).resolves.toBeUndefined();
  });

  it("rejects once the session was let go", async () => {
    const { detach } = stage();
    await detach.detach("v1", "v1");
    await expect(detach.served).rejects.toThrow("handed to another shim");
  });

  it("settles for a teardown whichever way the detach went", async () => {
    const { detach } = stage({ flush: () => Promise.resolve(1) });
    const outcome = detach.detach("v1", "v1");
    await outcome;
    await expect(detach.settled).resolves.toBeUndefined();
  });
});

describe("controlBlocker", () => {
  it.each([
    { name: "nothing outstanding", waiting: { ours: [], asks: [], theirs: [] }, open: 0, want: undefined },
    { name: "an ask the gate holds", waiting: { ours: [], asks: ["a"], theirs: [] }, open: 1, want: undefined },
    { name: "a request of the shim's", waiting: { ours: ["o"], asks: [], theirs: [] }, open: 0, want: "the shim's" },
    { name: "a hook", waiting: { ours: [], asks: [], theirs: ["t"] }, open: 0, want: "the vendor's" },
    { name: "an ask the gate has not heard", waiting: { ours: [], asks: ["a"], theirs: [] }, open: 0, want: "the gate holds 0" },
    { name: "an ask answered but not yet told to the vendor", waiting: { ours: [], asks: ["a", "b"], theirs: [] }, open: 1, want: "waits on 2" },
  ])("for $name", ({ waiting, open, want }) => {
    const child = new ScriptedHeldChild(REF, () => undefined);
    child.waiting = waiting;
    const said = controlBlocker(child, open);
    if (want === undefined) expect(said).toBeUndefined();
    else expect(said).toContain(want);
  });
});
