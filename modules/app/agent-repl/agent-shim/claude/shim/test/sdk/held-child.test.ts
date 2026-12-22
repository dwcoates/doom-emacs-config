/**
 * The held vendor child, over a holder this process plays.
 *
 * The holder is a socket and a few files, so the suite serves the socket itself
 * and answers the signals the shim sends the holder's pid. What the real binary
 * does with the same socket is its own suite's (agent-shim/vendor-holder) and
 * test/integration/held-child.test.ts's, where the two meet.
 */
import { once } from "node:events";
import fs from "node:fs";
import net from "node:net";
import path from "node:path";
import { createInterface } from "node:readline";
import type { SpawnOptions } from "@anthropic-ai/claude-agent-sdk";
import { afterEach, describe, expect, it, onTestFinished, vi } from "vitest";
import {
  barrierToken,
  BARRIER_TYPE,
  CUT_BOUND_MS,
  endLeftoverChild,
  HeldChild,
  heldChildRecord,
  heldChildSpawner,
  HOLDER_BIN_ENV,
  holderBinaryPath,
  holderPlace,
  type HeldChildControl,
  type HeldChildRef,
  type HolderPlace,
} from "../../src/sdk/held-child.js";
import { logRecordsSince, logSinkMark, untilLogged } from "../log-records.js";
import { testTempDir } from "../temp-dir.js";

/**
 * Every holder played so far, by a pid no process has. EACH HAS ITS OWN, so a
 * child of an earlier case that is still ending signals its own holder and
 * never the one a later case reads.
 */
const PLAYED = new Map<number, PlayedHolder>();
const FIRST_HOLDER_PID = 900_000_000;

/** The holder's half of the protocol, played here. */
class PlayedHolder {
  readonly ref: HeldChildRef;
  /** What the shim signalled the holder, in order, as `name` or `group:name`. */
  readonly signals: string[] = [];
  /** Everything the shim wrote to the child. */
  written = "";
  /** Whether a detach is taken when it is asked for. */
  takesDetach = true;
  private readonly server: net.Server;
  private readonly clients: net.Socket[] = [];
  private readonly arrivals: ((client: net.Socket) => void)[] = [];

  constructor() {
    const dir = testTempDir("hc-");
    this.ref = {
      socket: path.join(dir, "s"),
      exitFile: path.join(dir, "exit"),
      stderrFile: path.join(dir, "err"),
      stderrRead: 0,
      holderPid: FIRST_HOLDER_PID + PLAYED.size,
    };
    PLAYED.set(this.ref.holderPid, this);
    fs.writeFileSync(this.ref.stderrFile, "");
    this.server = net.createServer({ allowHalfOpen: true }, (client) => {
      client.on("data", (chunk: Buffer) => (this.written += chunk.toString()));
      client.on("error", () => undefined);
      this.clients.push(client);
      for (const arrived of this.arrivals.splice(0)) arrived(client);
    });
    vi.spyOn(process, "kill").mockImplementation((pid, name) => {
      const signalled = PLAYED.get(Math.abs(pid));
      if (signalled === undefined) throw new Error(`the suite signals no process, and ${pid} was signalled ${String(name)}`);
      signalled.signals.push(pid < 0 ? `group:${String(name)}` : String(name));
      if (name === "SIGUSR1" && signalled.takesDetach) signalled.client.end();
      return true;
    });
    onTestFinished(() => {
      for (const client of this.clients) client.destroy();
      this.server.close();
    });
  }

  async listen(): Promise<this> {
    this.server.listen(this.ref.socket);
    await once(this.server, "listening");
    return this;
  }

  /** The client served now. */
  get client(): net.Socket {
    const client = this.clients.at(-1);
    if (client === undefined) throw new Error("the played holder has no client");
    return client;
  }

  /** The next client to connect. */
  next(): Promise<net.Socket> {
    return new Promise((resolve) => this.arrivals.push(resolve));
  }

  say(...lines: object[]): void {
    this.client.write(lines.map((line) => `${JSON.stringify(line)}\n`).join(""));
  }

  /** The child ends: its exit is written, then the client's stream ends. */
  exit(how: { code?: number; signal?: number }): void {
    fs.writeFileSync(this.ref.exitFile, JSON.stringify(how));
    this.client.end();
  }

  stopListening(): void {
    this.server.close();
  }
}

function options(over: Partial<SpawnOptions> = {}): SpawnOptions {
  return { command: process.execPath, args: [], env: process.env, signal: new AbortController().signal, ...over };
}

/** The child as the SDK reads it, line by line. */
class Reader {
  readonly lines: Record<string, unknown>[] = [];
  private readonly waits: { check: () => boolean; done: () => void }[] = [];

  constructor(child: HeldChild) {
    createInterface({ input: child.stdout }).on("line", (line) => {
      this.lines.push(JSON.parse(line) as Record<string, unknown>);
      for (const wait of this.waits.splice(0)) if (wait.check()) wait.done();
      else this.waits.push(wait);
    });
  }

  /** Resolves once a line CHECK accepts was read. */
  until(check: (line: Record<string, unknown>) => boolean): Promise<void> {
    return new Promise((resolve) => {
      const met = (): boolean => this.lines.some(check);
      if (met()) resolve();
      else this.waits.push({ check: met, done: resolve });
    });
  }
}

/** A child attached to a played holder, with its client connected. */
async function attached(undelivered = "", holder?: PlayedHolder): Promise<{ holder: PlayedHolder; child: HeldChild; reader: Reader }> {
  const played = holder ?? (await new PlayedHolder().listen());
  const arrived = played.next();
  const child = HeldChild.attach(options(), { child: played.ref, undelivered: Buffer.from(undelivered) });
  child.on("error", () => undefined);
  const reader = new Reader(child);
  await arrived;
  await reached(child);
  return { holder: played, child, reader };
}

/** Resolves once CHILD's own end of the connection is up: its writes wait for that. */
function reached(child: HeldChild): Promise<void> {
  return new Promise((resolve) => child.stdin.write("", () => resolve()));
}

/** Hold CHILD and wait until the reader came to the barrier. */
async function held({ child, reader }: { child: HeldChild; reader: Reader }): Promise<void> {
  const token = child.hold();
  await reader.until((line) => line.token === token);
}

function write(child: HeldChild, line: object): Promise<void> {
  return new Promise((resolve, reject) => child.stdin.write(`${JSON.stringify(line)}\n`, (err) => (err ? reject(err) : resolve())));
}

afterEach(() => {
  delete process.env[HOLDER_BIN_ENV];
  vi.restoreAllMocks();
  vi.useRealTimers();
});

describe("where the holder and its files are", () => {
  it("takes the binary the environment names", () => {
    process.env[HOLDER_BIN_ENV] = "/x/holder";
    expect(holderBinaryPath()).toBe("/x/holder");
  });
  it("takes the installed binary when the environment names none", () => {
    expect(holderBinaryPath()).toMatch(/\.cache\/agent-repl\/bin\/vendor-holder$/);
  });
  it("names a holder's files for the workspace, under the state root", () => {
    expect(holderPlace("/state", "aaaa000011112222")).toEqual({ dir: "/state/vendor", workspace: "aaaa000011112222" });
  });
});

describe("barrierToken", () => {
  it("answers a barrier's token", () => expect(barrierToken({ type: BARRIER_TYPE, token: "t" })).toBe("t"));
  it("answers nothing for a line of the vendor's", () => expect(barrierToken({ type: "assistant", token: "t" })).toBeUndefined());
  it("answers nothing for a barrier with no token", () => expect(barrierToken({ type: BARRIER_TYPE })).toBeUndefined());
});

describe("a child the SDK reads and writes", () => {
  it("is given the child's lines", async () => {
    const { holder, reader } = await attached();
    holder.say({ type: "a" });
    await reader.until((line) => line.type === "a");
  });

  it("is given a line that came in two pieces once it is whole", async () => {
    const { holder, reader } = await attached();
    holder.client.write('{"type":"a"}\n{"type":');
    await reader.until((line) => line.type === "a");
    expect(reader.lines).toHaveLength(1);
    holder.client.write('"b"}\n');
    await reader.until((line) => line.type === "b");
  });

  it("is given the undelivered bytes before anything new", async () => {
    const holder = await new PlayedHolder().listen();
    const arrived = holder.next();
    const attaching = attached('{"type":"old"}\n{"type":"ne', holder);
    (await arrived).write('w"}\n');
    const { reader } = await attaching;
    await reader.until((line) => line.type === "new");
    expect(reader.lines.map((line) => line.type)).toEqual(["old", "new"]);
  });

  it("writes the SDK's lines to the child", async () => {
    const { holder, child } = await attached();
    const got = once(holder.client, "data");
    await write(child, { type: "user" });
    await got;
    expect(holder.written).toBe('{"type":"user"}\n');
  });

  it("closes its end of the socket when the SDK ends stdin", async () => {
    const { holder, child } = await attached();
    const ended = once(holder.client, "end");
    child.stdin.end();
    await ended;
  });

  it("reports the exit code its holder wrote", async () => {
    const { holder, child } = await attached();
    const exited = once(child, "exit");
    holder.exit({ code: 3 });
    expect(await exited).toEqual([3, null]);
    expect(child.exitCode).toBe(3);
  });

  it("reports the signal its holder wrote", async () => {
    const { holder, child } = await attached();
    const exited = once(child, "exit");
    holder.exit({ signal: 15 });
    expect(await exited).toEqual([null, "SIGTERM"]);
    expect(child.signalCode).toBe("SIGTERM");
  });

  it("removes its files once the child ended", async () => {
    const { holder, child } = await attached();
    const exited = once(child, "exit");
    holder.exit({ code: 0 });
    await exited;
    expect(fs.existsSync(holder.ref.exitFile) || fs.existsSync(holder.ref.stderrFile)).toBe(false);
  });

  it("kills what is left when the holder goes away without an exit", async () => {
    const mark = logSinkMark();
    const { holder, child } = await attached();
    const exited = once(child, "exit");
    holder.stopListening();
    holder.client.destroy();
    expect(await exited).toEqual([null, "SIGKILL"]);
    expect(holder.signals).toEqual(["group:SIGKILL"]);
    expect(logRecordsSince(mark).find((record) => record.level === "error")?.message).toBe("the vendor child could not be joined again");
  });

  it("gives what the child wrote to its stderr file", async () => {
    const holder = await new PlayedHolder().listen();
    fs.writeFileSync(holder.ref.stderrFile, "a complaint");
    const { child } = await attached("", holder);
    const [chunk] = (await once(child.stderr, "data")) as [Buffer];
    expect(chunk.toString()).toBe("a complaint");
  });

  it("gives only the stderr the shim before it had not read", async () => {
    const holder = await new PlayedHolder().listen();
    fs.writeFileSync(holder.ref.stderrFile, "readunread");
    const child = HeldChild.attach(options(), { child: { ...holder.ref, stderrRead: 4 }, undelivered: Buffer.alloc(0) });
    const [chunk] = (await once(child.stderr, "data")) as [Buffer];
    expect(chunk.toString()).toBe("unread");
  });

  it("logs a stderr file it cannot read", async () => {
    const mark = logSinkMark();
    const { holder, child } = await attached();
    const exited = once(child, "exit");
    fs.rmSync(holder.ref.stderrFile);
    holder.exit({ code: 0 });
    await exited;
    expect(logRecordsSince(mark).map((record) => record.message)).toContain("the vendor child's stderr file could not be read");
  });
});

describe("signalling a held child", () => {
  it("signals the holder, which forwards it", async () => {
    const { holder, child } = await attached();
    expect(child.kill("SIGTERM")).toBe(true);
    expect(child.killed).toBe(true);
    expect(holder.signals).toEqual(["SIGTERM"]);
  });

  it("kills the holder's whole group, since a kill is not forwarded", async () => {
    const { holder, child } = await attached();
    child.kill("SIGKILL");
    expect(holder.signals).toEqual(["group:SIGKILL"]);
  });

  it("answers false when the holder is gone", async () => {
    const { child } = await attached();
    vi.spyOn(process, "kill").mockImplementation(() => {
      throw Object.assign(new Error("no such process"), { code: "ESRCH" });
    });
    expect(child.kill("SIGTERM")).toBe(false);
  });

  it("raises a signal the system refuses", async () => {
    const { child } = await attached();
    vi.spyOn(process, "kill").mockImplementation(() => {
      throw Object.assign(new Error("not permitted"), { code: "EPERM" });
    });
    expect(() => child.kill("SIGTERM")).toThrow("not permitted");
  });

  it("answers false for a group of ended processes nobody reaped yet", async () => {
    const { child } = await attached();
    vi.spyOn(process, "kill").mockImplementation(() => {
      throw Object.assign(new Error("kill EPERM"), { code: "EPERM" });
    });
    expect(child.kill("SIGKILL")).toBe(false);
  });

  it("ends the child when the SDK aborts", async () => {
    const holder = await new PlayedHolder().listen();
    const abort = new AbortController();
    const arrived = holder.next();
    const child = HeldChild.attach(options({ signal: abort.signal }), { child: holder.ref, undelivered: Buffer.alloc(0) });
    await arrived;
    await reached(child);
    abort.abort();
    expect(holder.signals).toEqual(["SIGTERM"]);
  });

  it("signals nothing once the child was let go", async () => {
    const played = await attached();
    await held(played);
    await played.child.cut();
    expect(played.child.kill("SIGTERM")).toBe(false);
    expect(played.holder.signals).toEqual(["SIGUSR1"]);
  });
});

describe("the control requests nobody has answered", () => {
  const ask = { type: "control_request", request_id: "ask", request: { subtype: "can_use_tool" } };
  const hook = { type: "control_request", request_id: "hook", request: { subtype: "hook_callback" } };
  const ours = { type: "control_request", request_id: "ours", request: { subtype: "set_model" } };

  it.each([
    { name: "an ask", said: [ask], wrote: [], want: { ours: [], asks: ["ask"], theirs: [] } },
    { name: "a hook", said: [hook], wrote: [], want: { ours: [], asks: [], theirs: ["hook"] } },
    { name: "a request of the shim's", said: [], wrote: [ours], want: { ours: ["ours"], asks: [], theirs: [] } },
    { name: "an ask the shim answered", said: [ask], wrote: [{ type: "control_response", response: { request_id: "ask" } }], want: { ours: [], asks: [], theirs: [] } },
    { name: "an ask the vendor withdrew", said: [ask, { type: "control_cancel_request", request_id: "ask" }], wrote: [], want: { ours: [], asks: [], theirs: [] } },
    { name: "a request of the shim's it withdrew", said: [], wrote: [ours, { type: "control_cancel_request", request_id: "ours" }], want: { ours: [], asks: [], theirs: [] } },
    {
      name: "the prompts an initialize's answer repeats",
      said: [{ type: "control_response", response: { request_id: "ours", pending_permission_requests: [ask], pending_user_dialog_requests: [hook] } }],
      wrote: [],
      want: { ours: [], asks: ["ask"], theirs: ["hook"] },
    },
  ])("counts $name", async ({ said, wrote, want }) => {
    const { holder, child, reader } = await attached();
    if (said.length > 0) holder.say(...said);
    holder.say({ type: "last" });
    await reader.until((line) => line.type === "last");
    for (const line of wrote) await write(child, line);
    expect(child.outstanding()).toEqual(want);
  });

  it("drops a request of the shim's once the vendor answered it", async () => {
    const { holder, child, reader } = await attached();
    await write(child, ours);
    holder.say({ type: "control_response", response: { request_id: "ours" } });
    await reader.until((line) => line.type === "control_response");
    expect(child.outstanding().ours).toEqual([]);
  });

  it("counts nothing for a line that only mentions a control message", async () => {
    const { holder, child, reader } = await attached();
    holder.say({ type: "assistant", text: 'he wrote "control_request" there' });
    await reader.until((line) => line.type === "assistant");
    expect(child.outstanding()).toEqual({ ours: [], asks: [], theirs: [] });
  });

  it("logs a control line that is not JSON and counts none", async () => {
    const mark = logSinkMark();
    const { child } = await attached();
    child.stdin.write('{"type":"control_request"\n');
    expect(child.outstanding().ours).toEqual([]);
    expect(logRecordsSince(mark).map((record) => record.message)).toContain("a line naming a control message is not JSON; it is counted as none");
  });
});

describe("letting a child go", () => {
  it("hands the SDK a barrier and nothing after it", async () => {
    const played = await attached();
    await held(played);
    played.holder.say({ type: "after" });
    // THE CUT READS THE SOCKET TO ITS END, so by then `after` has arrived.
    const cut = await played.child.cut();
    expect(Buffer.from(cut.undelivered).toString()).toContain("after");
    expect(played.reader.lines.map((line) => line.type)).toEqual([BARRIER_TYPE]);
  });

  it("delivers what it held once released", async () => {
    const played = await attached();
    await held(played);
    played.holder.say({ type: "after" });
    played.child.release();
    await played.reader.until((line) => line.type === "after");
  });

  it("answers the bytes the SDK was never given, a partial line included", async () => {
    const played = await attached();
    await held(played);
    played.holder.client.write('{"type":"after"}\n{"ty');
    const cut = await played.child.cut();
    expect(Buffer.from(cut.undelivered).toString()).toBe('{"type":"after"}\n{"ty');
    expect(cut.child).toEqual(played.holder.ref);
  });

  it("gives the child everything the SDK had written before the holder hears the close", async () => {
    const played = await attached();
    await held(played);
    for (let n = 0; n < 50; n++) played.child.stdin.write(`{"n":${n}}\n`);
    const ended = once(played.holder.client, "end");
    await played.child.cut();
    await ended;
    expect(played.holder.written.trim().split("\n")).toHaveLength(50);
  });

  it("drops and logs what the SDK writes after the child was let go", async () => {
    const mark = logSinkMark();
    const played = await attached();
    await held(played);
    await played.child.cut();
    await write(played.child, { type: "late" });
    expect(logRecordsSince(mark).find((record) => record.level === "error")?.message).toContain("wrote to a vendor child this shim let go");
  });

  it("lets the SDK end stdin after the child was let go, touching nothing", async () => {
    const played = await attached();
    await held(played);
    await played.child.cut();
    const finished = once(played.child.stdin, "finish");
    played.child.stdin.end();
    await finished;
    expect(played.holder.signals).toEqual(["SIGUSR1"]);
  });

  it("rejects when the child ended first, and reports its exit", async () => {
    const played = await attached();
    await held(played);
    const exited = once(played.child, "exit");
    fs.writeFileSync(played.holder.ref.exitFile, JSON.stringify({ code: 0 }));
    await expect(played.child.cut()).rejects.toThrow("ended while it was being let go");
    expect(await exited).toEqual([0, null]);
  });

  it("keeps the child when the holder does not take the detach in time", async () => {
    const played = await attached();
    await held(played);
    played.holder.takesDetach = false;
    vi.useFakeTimers({ toFake: ["setTimeout", "clearTimeout"] });
    const cut = expect(played.child.cut()).rejects.toThrow("took longer than");
    await vi.advanceTimersByTimeAsync(CUT_BOUND_MS);
    await cut;
    vi.useRealTimers();
    played.child.release();
    played.holder.say({ type: "still-here" });
    await played.reader.until((line) => line.type === "still-here");
  });

  it("joins the child again when the holder takes a detach it had given up on", async () => {
    const played = await attached();
    const again = played.holder.next();
    played.holder.client.end();
    (await again).write('{"type":"rejoined"}\n');
    await played.reader.until((line) => line.type === "rejoined");
  });

  it("serves on after it takes back a child it let go", async () => {
    const played = await attached();
    await held(played);
    await played.child.cut();
    const again = played.holder.next();
    await played.child.rejoin();
    played.child.release();
    (await again).write('{"type":"back"}\n');
    await played.reader.until((line) => line.type === "back");
  });

  it("reports the child ended when it cannot be taken back", async () => {
    const mark = logSinkMark();
    const played = await attached();
    await held(played);
    await played.child.cut();
    played.holder.stopListening();
    const exited = once(played.child, "exit");
    await expect(played.child.rejoin()).rejects.toThrow();
    expect(await exited).toEqual([null, "SIGKILL"]);
    expect(logRecordsSince(mark).map((record) => record.message)).toContain(
      "a vendor child let go could not be taken back; its holder is gone, so the child is",
    );
  });

  it.each([
    { name: "hold a child already held", act: async (child: HeldChild) => { child.hold(); child.hold(); await Promise.resolve(); } },
    { name: "release a child that is not held", act: async (child: HeldChild) => { child.release(); await Promise.resolve(); } },
    { name: "cut a child that is not held", act: async (child: HeldChild) => { await child.cut(); } },
  ])("refuses to $name", async ({ act }) => {
    const { child } = await attached();
    await expect(act(child)).rejects.toThrow("held child: cannot");
  });

  it("lets a release after the child ended pass", async () => {
    const { holder, child } = await attached();
    const exited = once(child, "exit");
    holder.exit({ code: 0 });
    await exited;
    expect(() => child.release()).not.toThrow();
  });
});

describe("starting a child", () => {
  let place: HolderPlace;

  /** A holder script whose body is BODY. */
  function installHolder(body: string): void {
    const dir = testTempDir("hc-bin-");
    const file = path.join(dir, "holder");
    fs.writeFileSync(file, `#!/bin/sh\n${body}\n`, { mode: 0o755 });
    process.env[HOLDER_BIN_ENV] = file;
    place = holderPlace(dir, "aaaa000011112222");
  }

  /** The error CHILD reports, as the arguments `once` gives. */
  function failure(child: HeldChild): Promise<unknown[]> {
    return new Promise((resolve) => child.once("error", (err) => resolve([err])));
  }

  function spawned(over: Partial<SpawnOptions> = {}): { child: HeldChild; recorded: HeldChildRef[] } {
    const recorded: HeldChildRef[] = [];
    const child = HeldChild.spawn(options(over), place, (ref) => recorded.push(ref));
    return { child, recorded };
  }

  it("fails as a spawn does when the command is not there", async () => {
    installHolder("exit 0");
    const { child, recorded } = spawned({ command: "/no/such/claude" });
    const [err] = (await failure(child)) as [NodeJS.ErrnoException];
    expect(err.code).toBe("ENOENT");
    expect(recorded).toEqual([]);
  });

  it("fails as a spawn does when the command may not be run", async () => {
    installHolder("exit 0");
    const file = path.join(testTempDir("hc-cmd-"), "claude");
    fs.writeFileSync(file, "", { mode: 0o644 });
    const { child } = spawned({ command: file });
    const [err] = (await failure(child)) as [NodeJS.ErrnoException];
    expect(err.code).toBe("EACCES");
  });

  it("fails as a spawn does when a bare command is on no PATH", async () => {
    installHolder("exit 0");
    const { child } = spawned({ command: "no-such-claude", env: { PATH: "/no/such/dir" } });
    const [err] = (await failure(child)) as [NodeJS.ErrnoException];
    expect(err.code).toBe("ENOENT");
  });

  it("fails when the holder is not installed", async () => {
    installHolder("exit 0");
    process.env[HOLDER_BIN_ENV] = "/no/such/holder";
    const { child, recorded } = spawned();
    const [err] = (await failure(child)) as [NodeJS.ErrnoException];
    expect(err.message).toContain("/no/such/holder");
    expect(recorded).toEqual([]);
    expect(() => child.ref).toThrow("no holder was ever started");
    expect(child.kill("SIGTERM")).toBe(false);
  });

  it("ends the child and logs the holder's own words when it dies before it holds one", async () => {
    installHolder("echo 'cannot bind' >&2; exit 4");
    const kills: string[] = [];
    vi.spyOn(process, "kill").mockImplementation((pid, name) => {
      kills.push(`${pid < 0 ? "group" : "process"}:${String(name)}`);
      return true;
    });
    const mark = logSinkMark();
    const { child, recorded } = spawned();
    expect(await once(child, "exit")).toEqual([null, "SIGKILL"]);
    expect(recorded.map((ref) => ref.socket.replace(/[0-9a-f]{8}\.sock$/, "ID.sock"))).toEqual([path.join(place.dir, "aaaa000011112222.ID.sock")]);
    expect(kills).toEqual(["group:SIGKILL"]);
    const [failed] = await untilLogged(mark, (records) => records.some((record) => record.level === "error"));
    expect(JSON.stringify(failed)).toContain("cannot bind");
  });

  it("tells the caller which child it holds", async () => {
    installHolder("exit 0");
    vi.spyOn(process, "kill").mockReturnValue(true);
    let held: HeldChildControl | undefined;
    const spawner = heldChildSpawner({ source: { kind: "spawn", place, record: () => undefined }, onHeld: (child) => (held = child) });
    const child = spawner(options()) as HeldChild;
    expect(held).toBe(child);
    await once(child, "exit");
  });

  it("tells the caller which child it took over", async () => {
    const holder = await new PlayedHolder().listen();
    let held: HeldChildControl | undefined;
    const arrived = holder.next();
    const child = heldChildSpawner({ source: { kind: "attach", cut: { child: holder.ref, undelivered: Buffer.alloc(0) } }, onHeld: (it) => (held = it) })(options());
    await arrived;
    expect(held).toBe(child);
    expect(held?.ref).toEqual(holder.ref);
    await reached(child as HeldChild);
  });
});

describe("the record of a workspace's running child", () => {
  const ref = (socket: string): HeldChildRef => ({ socket, exitFile: `${socket}.exit`, stderrFile: `${socket}.err`, stderrRead: 0, holderPid: FIRST_HOLDER_PID });

  it("ends the child it names and forgets it", async () => {
    const holder = await new PlayedHolder().listen();
    const file = path.join(testTempDir("hc-rec-"), "deep", "held.json");
    const record = heldChildRecord(file);
    record.keep(holder.ref);
    const arrived = holder.next();
    const ended = record.endLeftover();
    const client = await arrived;
    client.end();
    holder.stopListening();
    await ended;
    expect(fs.existsSync(file)).toBe(false);
  });

  it("does nothing when it names no child", async () => {
    await expect(heldChildRecord(path.join(testTempDir("hc-rec-"), "held.json")).endLeftover()).resolves.toBeUndefined();
  });

  it("forgets the child that ended", () => {
    const file = path.join(testTempDir("hc-rec-"), "held.json");
    const record = heldChildRecord(file);
    record.keep(ref("/a"));
    record.forget(ref("/a"));
    expect(fs.existsSync(file)).toBe(false);
  });

  it("keeps a later child when an earlier one is forgotten", () => {
    const file = path.join(testTempDir("hc-rec-"), "held.json");
    const record = heldChildRecord(file);
    record.keep(ref("/b"));
    record.forget(ref("/a"));
    expect(fs.existsSync(file)).toBe(true);
  });

  it("raises a record it cannot read", async () => {
    const file = path.join(testTempDir("hc-rec-"), "held.json");
    fs.mkdirSync(file);
    await expect(heldChildRecord(file).endLeftover()).rejects.toThrow("EISDIR");
  });
});

describe("ending a child a dead shim left behind", () => {
  it("answers that none was running, and removes its files", async () => {
    const holder = new PlayedHolder();
    expect(await endLeftoverChild(holder.ref)).toBe(false);
    expect(fs.existsSync(holder.ref.stderrFile)).toBe(false);
  });

  it("closes the child's stdin and waits for it", async () => {
    const holder = await new PlayedHolder().listen();
    const arrived = holder.next();
    const ended = endLeftoverChild(holder.ref);
    const client = await arrived;
    client.end();
    holder.stopListening();
    expect(await ended).toBe(true);
    expect(holder.signals).toEqual([]);
  });

  it("kills one that outlives its bound, and says so", async () => {
    const mark = logSinkMark();
    const holder = await new PlayedHolder().listen();
    expect(await endLeftoverChild(holder.ref, -1)).toBe(true);
    expect(holder.signals).toEqual(["group:SIGKILL"]);
    expect(logRecordsSince(mark).find((record) => record.level === "error")?.message).toContain("it is killed");
  });

  it("raises a socket it cannot ask", async () => {
    const holder = new PlayedHolder();
    fs.writeFileSync(holder.ref.socket, "");
    await expect(endLeftoverChild(holder.ref)).rejects.toThrow("ENOTSOCK");
  });
});
