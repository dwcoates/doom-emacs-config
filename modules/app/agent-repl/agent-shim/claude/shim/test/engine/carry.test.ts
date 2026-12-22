/**
 * The carry: its file, and that every piece of a session's state is in it.
 */
import { create } from "@bufbuild/protobuf";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import v8 from "node:v8";
import { describe, expect, it, vi } from "vitest";
import {
  CarryUnreadableError,
  carryShape,
  copyCarry,
  dropCarries,
  heldChildFile,
  takeCarry,
  writeCarry,
  type SessionCarry,
} from "../../src/engine/carry.js";
import { compactionTracker } from "../../src/convert/session-updates.js";
import { createCallRegistry } from "../../src/convert/tool-calls.js";
import { createHookRegistry } from "../../src/convert/hooks.js";
import { createTaskKindRegistry } from "../../src/convert/detached.js";
import { StreamBlocks } from "../../src/convert/stream-events.js";
import { LiveWorkTable, ShellRunStarts } from "../../src/engine/detached.js";
import { ForegroundUnitTable } from "../../src/engine/foreground.js";
import { ForkPointTracker } from "../../src/engine/fork-point.js";
import { KeepaliveRewind, KeepaliveScope } from "../../src/engine/keepalive.js";
import { OpenActivity } from "../../src/engine/open-activity.js";
import { PeerAdmissions } from "../../src/engine/peer-send.js";
import { SessionPushes } from "../../src/engine/pushes.js";
import { RemoteControl } from "../../src/engine/remote-control.js";
import { OwnSends } from "../../src/engine/replays.js";
import { ResponseWait } from "../../src/engine/response-wait.js";
import { VendorSpendLedger } from "../../src/engine/vendor-spend.js";
import { conversationv1 } from "../../src/proto.js";
import type { HeldChildCut } from "../../src/sdk/held-child.js";
import { overTheWire } from "../over-the-wire.js";
import { testTempDir } from "../temp-dir.js";
import { ownerState } from "./carry-scan.js";

const CUT: HeldChildCut = {
  child: { socket: "/s", exitFile: "/x", stderrFile: "/e", stderrRead: 7, holderPid: 42 },
  undelivered: new Uint8Array([1, 2]),
};

/** A stand-in session: the file holds whatever it is given. */
const SESSION = { identity: { originalVendorSessionId: "o", vendorSessionId: "v" } } as unknown as SessionCarry;

function where(): { stateDir: string; workspaceKey: string } {
  return { stateDir: testTempDir("carry-"), workspaceKey: "ws" };
}

function unreadable(act: () => unknown): CarryUnreadableError {
  try {
    act();
  } catch (err) {
    if (err instanceof CarryUnreadableError) return err;
    throw err;
  }
  throw new Error("the carry was read");
}

describe("the carry's shape", () => {
  it("is absent when the sources were never bundled", () => {
    expect(carryShape()).toBeUndefined();
  });

  it("is the bundle's own once the bundler wrote it", () => {
    vi.stubGlobal("AGENT_REPL_CARRY_SHAPE", "abc");
    try {
      expect(carryShape()).toBe("abc");
    } finally {
      vi.unstubAllGlobals();
    }
  });
});

describe("the carry's file", () => {
  it("gives back the session and the child it was written with", () => {
    const file = writeCarry(where(), "shape", copyCarry(SESSION), CUT);
    expect(takeCarry(file, "shape")).toEqual({ shape: "shape", session: SESSION, cut: CUT });
  });

  it("is readable by its user alone", () => {
    const file = writeCarry(where(), "shape", copyCarry(SESSION), CUT);
    expect(fs.statSync(file).mode & 0o777).toBe(0o600);
  });

  it("leaves no partial file beside it", () => {
    const file = writeCarry(where(), "shape", copyCarry(SESSION), CUT);
    expect(fs.readdirSync(path.dirname(file))).toEqual([path.basename(file)]);
  });

  it("is a copy: what the session does later is not in it", () => {
    const session = { identity: { vendorSessionId: "before" } };
    const bytes = copyCarry(session as unknown as SessionCarry);
    session.identity.vendorSessionId = "after";
    expect(takeCarry(writeCarry(where(), "s", bytes, CUT), "s").session.identity.vendorSessionId).toBe("before");
  });

  it("keeps an object two parts share one object", () => {
    const turn = { id: 1 };
    const { a, b } = takeCarry(writeCarry(where(), "s", copyCarry({ a: turn, b: [turn] } as unknown as SessionCarry), CUT), "s")
      .session as unknown as { a: object; b: object[] };
    expect(b[0]).toBe(a);
  });

  it("is good for one attach", () => {
    const file = writeCarry(where(), "shape", copyCarry(SESSION), CUT);
    takeCarry(file, "shape");
    expect(fs.existsSync(file)).toBe(false);
  });

  it("is refused when it is not there, naming no child", () => {
    expect(unreadable(() => takeCarry("/no/such.carry", "shape")).cut).toBeUndefined();
  });

  it("is refused when it is torn, naming no child", () => {
    const file = path.join(testTempDir("carry-"), "torn.carry");
    fs.writeFileSync(file, "nonsense");
    expect(unreadable(() => takeCarry(file, "shape")).cut).toBeUndefined();
  });

  it("is refused when it is of another shape, naming the child to end", () => {
    const file = writeCarry(where(), "theirs", copyCarry(SESSION), CUT);
    const refused = unreadable(() => takeCarry(file, "ours"));
    expect(refused.cut).toEqual(CUT);
    expect(refused.message).toContain("theirs");
    expect(fs.existsSync(file)).toBe(false);
  });

  it("is refused by a build that reads none", () => {
    const file = writeCarry(where(), "theirs", copyCarry(SESSION), CUT);
    expect(unreadable(() => takeCarry(file, undefined)).message).toContain("reads none");
  });
});

describe("dropping a workspace's carries", () => {
  it("removes every one and says how many", () => {
    const at = where();
    const files = [writeCarry(at, "s", copyCarry(SESSION), CUT), writeCarry(at, "s", copyCarry(SESSION), CUT)];
    expect(dropCarries(at.stateDir, at.workspaceKey)).toBe(2);
    expect(files.some((file) => fs.existsSync(file))).toBe(false);
  });

  it("finds none where none was ever written", () => {
    const at = where();
    expect(dropCarries(at.stateDir, at.workspaceKey)).toBe(0);
  });

  it("raises a directory it cannot read", () => {
    const at = where();
    const file = writeCarry(at, "s", copyCarry(SESSION), CUT);
    const dir = path.dirname(file);
    fs.rmSync(dir, { recursive: true });
    fs.writeFileSync(dir, "");
    expect(() => dropCarries(at.stateDir, at.workspaceKey)).toThrow("ENOTDIR");
  });
});

it("names the held child's record inside the workspace's own directory", () => {
  const at = where();
  expect(path.relative(at.stateDir, heldChildFile(at.stateDir, "ws")).startsWith("..")).toBe(false);
  expect(heldChildFile(at.stateDir, "ws")).not.toBe(heldChildFile(at.stateDir, "other"));
});

describe("the messages a carry holds", () => {
  it("read back as the messages they were, large numbers, bytes and unset fields included", () => {
    const at = create(conversationv1.SessionDegradedWindowSchema, { component: "c", beganAtMs: 1n << 60n });
    const read = overTheWire(at);
    expect(read).toEqual(at);
    expect(read.$typeName).toBe("conversation.v1.SessionDegradedWindow");
    expect(read.extent.case).toBeUndefined();
  });
});

/**
 * Every owner of session state, and why each thing it holds that is NOT carried
 * may be left behind. A name with no reason fails the suite, so state added to
 * an owner is either carried or explained here.
 */
interface Owner {
  readonly file: string;
  readonly name: string;
  readonly carrier?: string;
  readonly left?: Readonly<Record<string, string>>;
}

const BLOCKS = "a detach waits until there is none (detachBlocker)";
const QUERY = "the query's own, made with each query";
const START = "spent by the time a session has started";

const OWNERS: readonly Owner[] = [
  {
    file: "engine/session.ts",
    name: "createEngine",
    carrier: "carried",
    left: {
      workspaceKey: "derived from the working directory",
      updateGaps: "a gap the swap falls in is not the vendor's, so counting starts again at the next prompt",
      releaseLock: "this process's claim, taken again by the next shim",
      releaseWorkspaceLock: "this process's claim, taken again by the next shim",
      query: QUERY,
      closedQueries: QUERY,
      childOf: QUERY,
      abort: QUERY,
      release: QUERY,
      prompts: QUERY,
      loop: QUERY,
      loopPark: QUERY,
      vendorExit: QUERY,
      pendingModel: `the verb that waits on it is running: ${BLOCKS}`,
      pendingEffort: `the verb that waits on it is running: ${BLOCKS}`,
      shimTurnEnd: `only a running StartTurn waits on it: ${BLOCKS}`,
      stopCommand: BLOCKS,
      stopRetired: BLOCKS,
      stopBound: BLOCKS,
      rollingBack: BLOCKS,
      restartSettling: BLOCKS,
      rollbackBoot: BLOCKS,
      verbsRunning: BLOCKS,
      backgroundRunning: BLOCKS,
      rewindWatch: BLOCKS,
      parkedBeatsInFlight: BLOCKS,
      standingDeath: BLOCKS,
      standingDown: BLOCKS,
      retryOwed: `a retry chain's standing, and a chain blocks: ${BLOCKS}`,
      contextProbe: `its reading is a control request: ${BLOCKS}`,
      planUsageProbe: `its reading is a control request: ${BLOCKS}`,
      started: "the attach sets it",
      starting: START,
      startResolve: START,
      startReject: START,
      startTimer: START,
      preInitKinds: START,
      preInitKindsDropped: START,
      liveSignalMisses: START,
      compactedForStart: START,
      pendingContextCuts: START,
      converterDefectThisMessage: "set and read within one message",
      lostRowsAtStandDown: "this process's exit code",
      watchers: "this process's streams: a reader opens its own again on the next shim",
      bashWatchers: "this process's streams: a reader opens its own again on the next shim",
      titleTail: "a cache over the transcript, read again from its start",
      transcriptIndex: "a cache over the transcript, read again from its start",
      OWNED_ARMS: "constant",
      childRecord: "the file's, not this process's",
      detach: "the hand-off itself",
    },
  },
  {
    file: "engine/pushes.ts",
    name: "SessionPushes",
    left: {
      subscribers: "this process's streams: a reader opens its own again on the next shim",
      standingDown: "set only as this process ends",
      REPLAYED: "constant",
    },
  },
  { file: "engine/detached.ts", name: "LiveWorkTable" },
  { file: "engine/detached.ts", name: "ShellRunStarts" },
  { file: "engine/foreground.ts", name: "ForegroundUnitTable" },
  { file: "engine/open-activity.ts", name: "OpenActivity" },
  { file: "engine/keepalive.ts", name: "KeepaliveRewind" },
  { file: "engine/keepalive.ts", name: "KeepaliveScope", left: { send: `uncarried: ${BLOCKS}` } },
  { file: "engine/keepalive.ts", name: "KeepaliveCadence", left: { handle: "a timer, armed again from what is carried" } },
  { file: "engine/fork-point.ts", name: "ForkPointTracker" },
  { file: "engine/measurements.ts", name: "Measurements" },
  { file: "engine/measurements.ts", name: "CumulativeHistogram" },
  { file: "engine/vendor-spend.ts", name: "VendorSpendLedger" },
  { file: "engine/sends.ts", name: "SendLedger" },
  { file: "engine/response-wait.ts", name: "ResponseWait" },
  { file: "engine/replays.ts", name: "OwnSends" },
  { file: "engine/remote-control.ts", name: "RemoteControl", left: { chain: `a change under way is a verb or background work: ${BLOCKS}` } },
  { file: "engine/peer-send.ts", name: "PeerAdmissions", left: { waiting: `uncarried: ${BLOCKS}` } },
  {
    file: "engine/network-resume.ts",
    name: "NetworkResume",
    left: {
      chains: `uncarried: ${BLOCKS}`,
      waiting: `uncarried: ${BLOCKS}`,
      probing: `uncarried: ${BLOCKS}`,
      reprobe: "asked for only while a probe runs, and a probe blocks",
      handle: "a timer, started again from what is carried",
      stopped: "set only as this process ends",
    },
  },
  {
    file: "engine/vendor-error-retry.ts",
    name: "VendorErrorRetry",
    left: {
      chain: `uncarried: ${BLOCKS}`,
      handle: `a chain's timer, and a chain blocks: ${BLOCKS}`,
      pending: `a chain's statement, and a chain blocks: ${BLOCKS}`,
      latched: `a chain's wait, and a chain blocks: ${BLOCKS}`,
      stopped: "set only as this process ends",
    },
  },
  {
    file: "engine/skill-watch.ts",
    name: "SkillSetWatch",
    left: {
      started: "each shim starts its own watch",
      endProbe: "each shim starts its own watch",
      abandoned: "set only as this process ends",
    },
  },
  {
    file: "engine/permission-gate.ts",
    name: "PermissionGate",
    left: {
      rejoining: "asks waiting for the vendor to repeat them, settled before the attach answers",
      unlisten: "listeners on this process's signals",
      standDowns: "counts within one ask's opening, which blocks",
      lastStandDownReason: "read within one ask's opening, which blocks",
      lastStandDownHow: "read within one ask's opening, which blocks",
    },
  },
  {
    file: "engine/turn.ts",
    name: "TurnEngine",
    left: {
      interruptedKeepalives: `keep-alives, and a running one blocks: ${BLOCKS}`,
      starting: `a running StartTurn: ${BLOCKS}`,
    },
  },
  { file: "engine/identity.ts", name: "SessionIdentity" },
  { file: "convert/session-updates.ts", name: "compactionTracker" },
  { file: "convert/stream-events.ts", name: "StreamBlocks" },
  { file: "convert/tool-calls.ts", name: "createCallRegistry" },
  { file: "convert/hooks.ts", name: "createHookRegistry" },
  { file: "convert/detached.ts", name: "createTaskKindRegistry" },
];

describe("what a session's owners hold", () => {
  const SOURCES = fileURLToPath(new URL("../../src/", import.meta.url));
  const stateOf = (owner: Owner) => ownerState(fs.readFileSync(path.join(SOURCES, owner.file), "utf8"), owner.name, owner.carrier);

  it.each(OWNERS)("is carried by $name, or left behind for a stated reason", (owner) => {
    const { held, carried } = stateOf(owner);
    expect(held.filter((name) => !carried.includes(name)).sort()).toEqual(Object.keys(owner.left ?? {}).sort());
  });

  it("finds a class's fields, private and mutable, and what its carry reads", () => {
    const text = `class A {
      private a = 1; #b = new Map(); readonly c = new Set(); readonly d: number; static e = 1;
      constructor(private readonly f: number) {}
      carry() { return { a: this.a, b: this.#b }; }
    }`;
    const { held, carried } = ownerState(text, "A");
    expect(held).toEqual(["a", "#b", "c"]);
    expect(held.filter((name) => !carried.includes(name))).toEqual(["c"]);
  });

  it("finds a function's variables and collections, and what its carrier reads", () => {
    const text = `function make() {
      let a = 1; const b = new Map(); const c = 3; const d = [1];
      return { carry: () => ({ a, b }) };
    }`;
    const { held, carried } = ownerState(text, "make");
    expect(held).toEqual(["a", "b", "d"]);
    expect(held.filter((name) => !carried.includes(name))).toEqual(["d"]);
  });

  it("refuses an owner the source does not have", () => {
    expect(() => ownerState("class A {}", "B")).toThrow("no top-level class or function B");
  });
});

describe("an owner takes over exactly what the last one handed on", () => {
  /** Owners that adopt what they are given as it is; one with more to do has its own suite's cases. */
  const PLAIN: Readonly<Record<string, () => { carry(): unknown; adopt(carried: never): void }>> = {
    LiveWorkTable: () => new LiveWorkTable(),
    ShellRunStarts: () => new ShellRunStarts(),
    ForegroundUnitTable: () => new ForegroundUnitTable(),
    OpenActivity: () => new OpenActivity(() => 0),
    KeepaliveRewind: () => new KeepaliveRewind(),
    KeepaliveScope: () => new KeepaliveScope(),
    ForkPointTracker: () => new ForkPointTracker(),
    VendorSpendLedger: () => new VendorSpendLedger(),
    ResponseWait: () => new ResponseWait(() => undefined),
    OwnSends: () => new OwnSends(),
    RemoteControl: () => new RemoteControl(),
    PeerAdmissions: () => new PeerAdmissions(),
    SessionPushes: () => new SessionPushes(() => 0, "sha"),
    StreamBlocks: () => new StreamBlocks(),
    createCallRegistry,
    createHookRegistry,
    createTaskKindRegistry,
  };

  it.each(Object.entries(PLAIN))("%s", (_name, make) => {
    const fields = Object.keys(make().carry() as object);
    const handed = Object.fromEntries(fields.map((field) => [field, `the last one's ${field}`]));
    const next = make();
    next.adopt(handed as never);
    expect(fields.length).toBeGreaterThan(0);
    expect(next.carry()).toEqual(handed);
  });

  it("an open compaction", () => {
    const last = compactionTracker();
    last.begin("status-1");
    const next = compactionTracker();
    next.adopt(overTheWire(last.carry()));
    expect(next.take()).toBe("status-1");
  });

  it("a compaction read by a carry is still open", () => {
    const last = compactionTracker();
    last.begin("status-1");
    last.carry();
    expect(last.take()).toBe("status-1");
  });
});

it("a stored session is structured data alone", () => {
  expect(() => copyCarry({ identity: { act: () => undefined } } as unknown as SessionCarry)).toThrow();
  expect(v8.deserialize(copyCarry(SESSION))).toEqual(SESSION);
});
