/**
 * sdk/held-child.ts — the vendor child as the SDK sees it, held by
 * `vendor-holder` (agent-shim/vendor-holder) so it can outlive this shim.
 *
 * The holder carries bytes and nothing else, so everything a swap needs to know
 * about those bytes is here: where a line ends, which control requests are
 * unanswered, and how to stop between two lines.
 *
 * THE SDK SEES AN ORDINARY PROCESS. {@link HeldChild} is a `SpawnedProcess`
 * whose stdin and stdout are the holder's socket. Closing stdin closes the
 * shim's end of the socket, which ends the child's stdin, so a session ends
 * exactly as it does with no holder.
 *
 * LETTING GO, in order ({@link HeldChildControl}):
 *
 *   1. `hold` stops delivering the child's lines and hands the SDK one BARRIER
 *      line instead. When the message loop reads the barrier, every line before
 *      it was handled.
 *   2. `outstanding` says whether any control request is unanswered. One that
 *      is can never be answered after a swap: its other half is a promise in
 *      this process (grounded 2026-12-21 against claude 2.1.354: an in-process
 *      MCP call in flight at the cut is never answered). An open ask is the one
 *      exception, because the vendor puts it to its next client again.
 *   3. `cut` detaches: it answers the bytes the SDK was never given, which the
 *      next shim delivers first. `release` or `rejoin` undoes either step.
 */
import { spawn, type ChildProcess } from "node:child_process";
import { randomUUID } from "node:crypto";
import { EventEmitter } from "node:events";
import fs from "node:fs";
import net from "node:net";
import os from "node:os";
import path from "node:path";
import { PassThrough, Writable } from "node:stream";
import type { SpawnedProcess, SpawnOptions } from "@anthropic-ai/claude-agent-sdk";
import { bindLog } from "../log.js";
import { inZettelHome } from "../../../../logging/ts/home.js";

const LOGGER = bindLog("shim.sdk.held-child", { component: "shim-held-child", operation: "shim.sdk.held-child" });

/** Names the holder binary, for a suite or a world that builds its own. */
export const HOLDER_BIN_ENV = "ZETTEL_VENDOR_HOLDER_BIN";

/** The `vendor-holder` binary: the override, or where `bin/build-frontend.sh vendor-holder` installs it. */
export function holderBinaryPath(): string {
  const override = process.env[HOLDER_BIN_ENV];
  if (override !== undefined && override !== "") return override;
  return inZettelHome("bin", "vendor-holder");
}

/**
 * Where a holder's socket and files are: DIR, under names that begin with
 * WORKSPACE.
 *
 * THE NAME IS WHOSE CHILD IT IS, for a reader outside this shim. A child that
 * outlived the shim that started it is nobody's descendant, so its process tree
 * no longer says; the socket on the holder's command line does (the daemon's
 * internal/procmetrics counts it by that).
 */
export interface HolderPlace {
  readonly dir: string;
  readonly workspace: string;
}

/**
 * Where the holders of WORKSPACE's children are, under the daemon's state root as its shims' sockets are.
 * The names are short because a socket's whole path must fit 103 bytes (the daemon's stateroot.CheckSocketPathBudget).
 */
export function holderPlace(stateDir: string, workspace: string): HolderPlace {
  return { dir: path.join(stateDir, "vh"), workspace };
}

/**
 * How long a spawned holder has to say it holds the child.
 *
 * It is one exec, one socket and one more exec, the same work `shim-lock`'s
 * answer is, and it is given the same bound for the same reason: an expiry
 * refuses a real session start (locks.ts, `HOLDER_ANSWER_TIMEOUT_MS`).
 * Measured 2026-12-21: 33ms from the spawn to the child's first line.
 */
export const HOLDER_READY_BOUND_MS = 5_000;

/**
 * How long the holder has to end the detaching client's stdout.
 *
 * Measured 2026-12-21 over 200 cuts of a child writing without pause: 0.14ms at
 * the median, 0.75ms at worst. The bound is sized for a loaded host's stalls,
 * as the lock holder's is (locks.ts): an expiry gives up a swap that was about
 * to work, and until it the child only waits.
 */
export const CUT_BOUND_MS = 1_000;

/**
 * How long a detached child waits for its next shim before the holder ends it.
 *
 * The daemon's swap is the old shim's exit and one StartSession, whose own bound
 * is 60s; a child ended while the daemon still waits on the attach would lose
 * the work the swap exists to keep. So the bound is twice that one.
 */
export const DETACH_BOUND_MS = 120_000;

/**
 * How long a leftover child may take to end once its stdin closed, before it
 * is killed: twice the SDK's own escalation, as a replaced query's child gets
 * (engine/session.ts, `VENDOR_EXIT_BOUND_MS`).
 */
export const LEFTOVER_EXIT_BOUND_MS = 14_000;

/** The pause between two looks at whether a leftover holder is gone. */
const LEFTOVER_POLL_MS = 50;

/** The `type` of the one line this shim, never the vendor, writes to the SDK. */
export const BARRIER_TYPE = "zettel_barrier";

/** Which barrier MESSAGE is, or absence when the vendor said it. */
export function barrierToken(message: unknown): string | undefined {
  const line = message as { type?: unknown; token?: unknown };
  return line.type === BARRIER_TYPE && typeof line.token === "string" ? line.token : undefined;
}

/** A held child as another process can find it: what the carry and the record name. */
export interface HeldChildRef {
  readonly socket: string;
  readonly exitFile: string;
  readonly stderrFile: string;
  /** How much of the stderr file has been read. */
  readonly stderrRead: number;
  /** The holder's pid, which is also the process group it and the child are in. */
  readonly holderPid: number;
}

/** A child let go: where it is, and the bytes the SDK was never given. */
export interface HeldChildCut {
  readonly child: HeldChildRef;
  readonly undelivered: Uint8Array;
}

/** The control requests nobody has answered, by who asked. */
export interface OutstandingControl {
  /** The shim's own requests to the vendor. */
  readonly ours: readonly string[];
  /** The vendor's asks (`can_use_tool`), which it repeats to its next client. */
  readonly asks: readonly string[];
  /** Every other vendor request: a hook, an in-process MCP call, a dialog. */
  readonly theirs: readonly string[];
}

/** What the engine drives a held child with. */
export interface HeldChildControl {
  /** Stop delivering and hand the SDK one barrier line; answers its token. */
  hold(): string;
  /** Deliver again, whatever was held first. */
  release(): void;
  outstanding(): OutstandingControl;
  /** Let the child go. Rejects when the holder did not, and then the child is still this shim's. */
  cut(): Promise<HeldChildCut>;
  /** Take back a child {@link cut} let go, because the swap will not happen. */
  rejoin(): Promise<void>;
  readonly ref: HeldChildRef;
}

/** Where the workspace's running child is recorded, for the shim that finds it with no shim (engine/session.ts). */
export interface HeldChildRecord {
  /** Record the child this shim just started. */
  readonly keep: (ref: HeldChildRef) => void;
  /** REF ended: drop its record, unless a later child's is there now. */
  readonly forget: (ref: HeldChildRef) => void;
  /** End whatever child the record still names. The caller holds the workspace lock. */
  readonly endLeftover: () => Promise<void>;
}

/** The record kept in FILE. */
export function heldChildRecord(file: string): HeldChildRecord {
  const read = (): HeldChildRef | undefined => {
    let text: string;
    try {
      text = fs.readFileSync(file, "utf8");
    } catch (err) {
      if ((err as NodeJS.ErrnoException).code === "ENOENT") return undefined;
      throw err;
    }
    return JSON.parse(text) as HeldChildRef;
  };
  return {
    keep(ref) {
      fs.mkdirSync(path.dirname(file), { recursive: true });
      const temporary = `${file}.${process.pid}.tmp`;
      fs.writeFileSync(temporary, JSON.stringify(ref));
      fs.renameSync(temporary, file);
    },
    forget(ref) {
      if (read()?.socket === ref.socket) fs.rmSync(file, { force: true });
    },
    async endLeftover() {
      const left = read();
      if (left === undefined) return;
      await endLeftoverChild(left);
      fs.rmSync(file, { force: true });
    },
  };
}

/** Where a held child comes from: this shim starts it, or takes it over. */
export type HeldChildSource =
  | {
      readonly kind: "spawn";
      readonly place: HolderPlace;
      /** Told where the child is, before anything can need to find it. */
      readonly record: (ref: HeldChildRef) => void;
    }
  | { readonly kind: "attach"; readonly cut: HeldChildCut };

/** How a query asks for a held child, and is handed what drives it. */
export interface HeldChildRequest {
  readonly source: HeldChildSource;
  readonly onHeld: (child: HeldChildControl) => void;
}

/** The spawner a request makes: the SDK's child, held (sdk/real-query.ts, `vendorSpawner`). */
export function heldChildSpawner({ source, onHeld }: HeldChildRequest): (options: SpawnOptions) => SpawnedProcess {
  return (options) => {
    const child = source.kind === "spawn" ? HeldChild.spawn(options, source.place, source.record) : HeldChild.attach(options, source.cut);
    onHeld(child);
    return child;
  };
}

type State = "live" | "held" | "cutting" | "cut" | "ended";

const NEWLINE = 0x0a;

/** One line that may be a control message, read; anything else is absence. */
function controlLine(line: string): Record<string, unknown> | undefined {
  // PARSED ONLY WHEN IT CAN MATTER: a stream delta never names a control type,
  // and parsing every line twice would cost the hot path for nothing.
  if (!line.includes('"control_')) return undefined;
  try {
    const parsed = JSON.parse(line) as Record<string, unknown>;
    return typeof parsed.type === "string" && parsed.type.startsWith("control_") ? parsed : undefined;
  } catch (err) {
    // The SDK reads the same line and drops it as non-JSON.
    LOGGER.error({ cause: err, bytes: line.length }, "a line naming a control message is not JSON; it is counted as none");
    return undefined;
  }
}

/** Every control request outstanding, kept from the lines that cross in each direction. */
class ControlLedger {
  private readonly ours = new Set<string>();
  private readonly asks = new Set<string>();
  private readonly theirs = new Set<string>();

  /** A line of the vendor's was delivered to the SDK. */
  fromVendor(line: string): void {
    const message = controlLine(line);
    if (message === undefined) return;
    if (message.type === "control_request") {
      this.theyAsked(message);
      return;
    }
    if (message.type === "control_cancel_request") {
      this.settleTheirs(message.request_id);
      return;
    }
    const response = message.response as { request_id?: unknown; pending_permission_requests?: unknown; pending_user_dialog_requests?: unknown };
    this.ours.delete(String(response.request_id));
    // AN INITIALIZE'S ANSWER REPEATS EVERY PROMPT NOBODY ANSWERED, and the SDK
    // takes each exactly as if its own line had just arrived.
    for (const repeated of [response.pending_permission_requests, response.pending_user_dialog_requests]) {
      if (Array.isArray(repeated)) for (const request of repeated) this.theyAsked(request as Record<string, unknown>);
    }
  }

  /** A line of the SDK's was written to the vendor. */
  fromShim(line: string): void {
    const message = controlLine(line);
    if (message === undefined) return;
    if (message.type === "control_request") this.ours.add(String(message.request_id));
    else if (message.type === "control_response") {
      this.settleTheirs((message.response as { request_id?: unknown }).request_id);
    } else if (message.type === "control_cancel_request") this.ours.delete(String(message.request_id));
  }

  snapshot(): OutstandingControl {
    return { ours: [...this.ours], asks: [...this.asks], theirs: [...this.theirs] };
  }

  private theyAsked(message: Record<string, unknown>): void {
    const request = message.request as { subtype?: unknown } | undefined;
    (request?.subtype === "can_use_tool" ? this.asks : this.theirs).add(String(message.request_id));
  }

  private settleTheirs(requestId: unknown): void {
    this.asks.delete(String(requestId));
    this.theirs.delete(String(requestId));
  }
}

/** The name of signal number N on this platform. */
function signalName(number: number): NodeJS.Signals | null {
  for (const [name, value] of Object.entries(os.constants.signals)) {
    if (value === number) return name as NodeJS.Signals;
  }
  return null;
}

/** Settle as WORK does, or reject once BOUND_MS passed, naming WHAT. */
function bounded<T>(work: Promise<T>, boundMs: number, what: string): Promise<T> {
  return new Promise<T>((resolve, reject) => {
    const timer = setTimeout(() => reject(new Error(`${what} took longer than ${boundMs}ms`)), boundMs);
    work.then(resolve, reject).finally(() => clearTimeout(timer));
  });
}

/** The socket at PATH, connected; its half-open end is ours to close. */
function connect(socket: string): Promise<net.Socket> {
  return new Promise((resolve, reject) => {
    // HALF OPEN IS THE DETACH: the holder ends its direction first and goes on
    // reading ours until we close it.
    const conn = net.createConnection({ path: socket, allowHalfOpen: true });
    conn.once("error", reject);
    conn.once("connect", () => {
      conn.off("error", reject);
      resolve(conn);
    });
  });
}

/**
 * Why COMMAND cannot be run, as the error a spawn of it would give, or absence
 * when it can.
 *
 * ASKED HERE because the holder is what this shim spawns, and the holder's own
 * failure to run COMMAND is an exit code to us. A start's retry label is read
 * from this errno (engine/start-failure.ts).
 */
function unrunnable(command: string, env: SpawnOptions["env"]): NodeJS.ErrnoException | undefined {
  const candidates = command.includes("/") ? [command] : (env.PATH ?? "").split(":").map((dir) => path.join(dir, command));
  let refusal: NodeJS.ErrnoException | undefined;
  for (const candidate of candidates) {
    try {
      fs.accessSync(candidate, fs.constants.X_OK);
      return undefined;
    } catch (err) {
      const error = err as NodeJS.ErrnoException;
      if (refusal === undefined || error.code !== "ENOENT") refusal = error;
    }
  }
  return refusal ?? Object.assign(new Error(`${command} is on no PATH`), { code: "ENOENT" });
}

/**
 * Signal PID, or the group -PID, answering whether anything there could still
 * be signaled.
 *
 * A GROUP OF UNREAPED ZOMBIES ANSWERS EPERM ON DARWIN, not ESRCH. The holder
 * and its child are both this user's, so EPERM for their group means only that:
 * everything in it has ended. For one process it is still a refusal.
 */
export function signal(pid: number, name: NodeJS.Signals): boolean {
  try {
    process.kill(pid, name);
    return true;
  } catch (err) {
    const code = (err as NodeJS.ErrnoException).code;
    if (code === "ESRCH" || (code === "EPERM" && pid < 0)) return false;
    throw err;
  }
}

/** One vendor child behind its holder. */
export class HeldChild extends EventEmitter implements SpawnedProcess, HeldChildControl {
  readonly stdin: Writable;
  readonly stdout = new PassThrough();
  /** What the child wrote to its stderr file, as a child's own stderr reads. */
  readonly stderr = new PassThrough();
  killed = false;
  exitCode: number | null = null;
  signalCode: NodeJS.Signals | null = null;
  /** The holder's pid, or absence when no holder could be spawned. */
  readonly pid: number | undefined;

  private state: State = "live";
  private readonly connected: Promise<void>;
  private conn: net.Socket | undefined;
  /** What the holder gave and the SDK was not: a partial line, or everything held. */
  private buffered: Buffer = Buffer.alloc(0);
  private written = "";
  private readonly control = new ControlLedger();
  private stderrRead: number;
  private stderrWatch: fs.FSWatcher | undefined;
  private endedForCut: (() => void) | undefined;

  private constructor(
    private readonly files: Omit<HeldChildRef, "stderrRead" | "holderPid">,
    options: SpawnOptions,
    holder: ChildProcess | undefined,
    cut: HeldChildCut | undefined,
    failure?: Error,
  ) {
    super();
    this.pid = holder === undefined ? cut?.child.holderPid : holder.pid;
    this.stderrRead = cut?.child.stderrRead ?? 0;
    this.stdin = new Writable({
      decodeStrings: false,
      write: (chunk: string | Buffer, _encoding, done) => this.write(chunk.toString(), done),
      final: (done) => this.endInput(done),
    });
    options.signal.addEventListener("abort", () => this.kill("SIGTERM"), { once: true });
    const ready = failure !== undefined ? Promise.reject(failure) : holder === undefined ? Promise.resolve() : this.awaitReady(holder);
    this.connected = ready.then(async () => {
      this.adopt(await connect(files.socket));
      this.watchStderr();
      if (cut !== undefined) this.receive(Buffer.from(cut.undelivered));
    });
    this.connected.catch((err: unknown) => {
      // NOTHING EVER RAN: the spawn's own `error` says so (`spawnFailed`).
      if (this.pid === undefined) return;
      LOGGER.error({ cause: err, socket: files.socket, holder_pid: this.pid }, "the vendor child's holder could not be reached; the child is ended");
      signal(-this.pid, "SIGKILL");
      this.finish(null, "SIGKILL");
    });
  }

  /** Start the child the SDK asked for, under a holder of its own. */
  static spawn(options: SpawnOptions, { dir, workspace }: HolderPlace, record: (ref: HeldChildRef) => void): HeldChild {
    fs.mkdirSync(dir, { recursive: true, mode: 0o700 });
    const base = path.join(dir, `${workspace}.${randomUUID().slice(0, 8)}`);
    const files = { socket: base, exitFile: `${base}.exit`, stderrFile: `${base}.err` };
    const refusal = unrunnable(options.command, options.env);
    if (refusal !== undefined) {
      const child = new HeldChild(files, options, undefined, undefined, refusal);
      // NEXT TICK, as a spawn's own error is, so the caller is listening.
      process.nextTick(() => child.spawnFailed(refusal));
      return child;
    }
    const args = ["--socket", files.socket, "--exit-file", files.exitFile, "--stderr", files.stderrFile];
    const holder = spawn(
      holderBinaryPath(),
      [...args, "--detach-bound", `${DETACH_BOUND_MS}ms`, "--", options.command, ...options.args],
      {
        ...(options.cwd === undefined ? {} : { cwd: options.cwd }),
        env: options.env,
        stdio: ["ignore", "pipe", "pipe"],
        // A GROUP OF ITS OWN, the child in it: the daemon signals this shim's
        // group, and that must reach neither.
        detached: true,
      },
    );
    const child = new HeldChild(files, options, holder, undefined);
    holder.once("error", (err) => {
      if (holder.pid === undefined) child.spawnFailed(err);
      else LOGGER.error({ cause: err, holder_pid: holder.pid }, "the vendor child's holder reported an error");
    });
    if (holder.pid !== undefined) record(child.ref);
    return child;
  }

  /** Take over the child another shim let go. */
  static attach(options: SpawnOptions, cut: HeldChildCut): HeldChild {
    return new HeldChild(cut.child, options, undefined, cut);
  }

  get ref(): HeldChildRef {
    if (this.pid === undefined) throw new Error("held child: no holder was ever started, so it has no reference");
    return { ...this.files, stderrRead: this.stderrRead, holderPid: this.pid };
  }

  kill(name: NodeJS.Signals): boolean {
    // LET GO, OR ENDED: the SDK closing its query says nothing to a child that
    // is no longer this shim's.
    if (this.state === "cut" || this.state === "ended" || this.pid === undefined) return false;
    this.killed = true;
    // SIGKILL cannot be forwarded, so it takes the holder and the child at once.
    return name === "SIGKILL" ? signal(-this.pid, name) : signal(this.pid, name);
  }

  /** Nothing was started: end what the SDK reads and say why, as a failed spawn does. */
  private spawnFailed(err: Error): void {
    this.state = "ended";
    this.stdout.end();
    this.stderr.end();
    this.emit("error", err);
  }

  // -- letting go -------------------------------------------------------------

  hold(): string {
    if (this.state !== "live") throw new Error(`held child: cannot hold a child that is ${this.state}`);
    this.state = "held";
    this.conn?.pause();
    const token = randomUUID();
    this.stdout.write(`${JSON.stringify({ type: BARRIER_TYPE, token })}\n`);
    return token;
  }

  release(): void {
    if (this.state === "ended") return;
    if (this.state !== "held") throw new Error(`held child: cannot release a child that is ${this.state}`);
    this.state = "live";
    this.deliver();
    this.conn?.resume();
  }

  outstanding(): OutstandingControl {
    return this.control.snapshot();
  }

  async cut(): Promise<HeldChildCut> {
    if (this.state !== "held") throw new Error(`held child: cannot cut a child that is ${this.state}`);
    const { conn, ref } = { conn: this.conn, ref: this.ref };
    if (conn === undefined) throw new Error("held child: cannot cut a child that was never reached");
    this.state = "cutting";
    const ended = new Promise<void>((resolve) => {
      this.endedForCut = resolve;
    });
    conn.resume();
    signal(ref.holderPid, "SIGUSR1");
    try {
      await bounded(ended, CUT_BOUND_MS, "the holder ending the detaching client's stdout");
    } catch (err) {
      // THE CHILD IS STILL OURS. The holder may yet take the detach; when it
      // does, `ended` finds no one waiting and joins it again.
      this.endedForCut = undefined;
      if (this.state === "cutting") this.state = "held";
      throw err;
    }
    if (fs.existsSync(this.files.exitFile)) {
      // THE CHILD ENDED FIRST, so this end of stream was its own.
      conn.end();
      this.childEnded();
      throw new Error("the vendor child ended while it was being let go");
    }
    // EVERYTHING THE SDK WROTE GOES FIRST: a write still queued behind another
    // is in our stream, not yet in the socket.
    await new Promise<void>((resolve) => this.stdin.write("", () => resolve()));
    // The holder has it all before it hears the close, and it keeps the child's
    // stdin open because it took the detach.
    await new Promise<void>((resolve) => conn.end(resolve));
    this.state = "cut";
    this.stderrWatch?.close();
    this.readStderr();
    return { child: this.ref, undelivered: this.buffered };
  }

  async rejoin(): Promise<void> {
    let conn: net.Socket;
    try {
      conn = await connect(this.files.socket);
    } catch (err) {
      LOGGER.error({ cause: err, holder_pid: this.pid ?? -1 }, "a vendor child let go could not be taken back; its holder is gone, so the child is");
      this.childEnded();
      throw err;
    }
    this.adopt(conn);
    this.conn?.pause();
    this.watchStderr();
    this.state = "held";
  }

  // -- the bytes --------------------------------------------------------------

  /** Wait for the holder's one line, `ready <child pid>`. */
  private awaitReady(holder: ChildProcess): Promise<void> {
    let said = "";
    let complaint = "";
    holder.stderr?.on("data", (chunk: Buffer) => {
      complaint = (complaint + chunk.toString()).slice(-2_000);
    });
    const ready = new Promise<void>((resolve, reject) => {
      holder.once("error", reject);
      holder.once("exit", (code, name) => {
        reject(new Error(`the holder ended (code ${String(code)}, signal ${String(name)}) before it held the child: ${complaint.trim()}`));
      });
      holder.stdout?.on("data", (chunk: Buffer) => {
        said += chunk.toString();
        if (!said.includes("\n")) return;
        LOGGER.info({ holder_pid: holder.pid ?? -1, said: said.trim(), socket: this.files.socket }, "the vendor child is held");
        // THIS SHIM MAY EXIT FIRST, and the holder must never hold it open.
        holder.unref();
        (holder.stdout as net.Socket | null)?.unref();
        (holder.stderr as net.Socket | null)?.unref();
        resolve();
      });
    });
    return bounded(ready, HOLDER_READY_BOUND_MS, "the holder starting the vendor child");
  }

  /** Read and write CONN from here on. */
  private adopt(conn: net.Socket): void {
    this.conn = conn;
    conn.on("data", (chunk: Buffer) => this.receive(chunk));
    conn.on("error", (err) => {
      if (this.conn !== conn || this.state === "cut" || this.state === "ended") return;
      LOGGER.error({ cause: err, holder_pid: this.pid ?? -1 }, "the connection to the vendor child's holder failed");
    });
    let over = false;
    const ended = (): void => {
      if (over || this.conn !== conn) return;
      over = true;
      this.streamEnded(conn);
    };
    conn.once("end", ended);
    conn.once("close", ended);
    if (this.state === "held") conn.pause();
  }

  private receive(chunk: Buffer): void {
    this.buffered = this.buffered.length === 0 ? chunk : Buffer.concat([this.buffered, chunk]);
    if (this.state === "live") this.deliver();
  }

  /** Give the SDK every whole line in hand, keeping a partial one. */
  private deliver(): void {
    const end = this.buffered.lastIndexOf(NEWLINE) + 1;
    if (end === 0) return;
    const whole = this.buffered.subarray(0, end);
    this.buffered = this.buffered.subarray(end);
    for (const line of whole.toString("utf8").split("\n")) this.control.fromVendor(line);
    if (this.stdout.write(whole)) return;
    const conn = this.conn;
    conn?.pause();
    this.stdout.once("drain", () => {
      if (this.state === "live") conn?.resume();
    });
  }

  private write(text: string, done: (err?: Error | null) => void): void {
    this.written += text;
    const lines = this.written.split("\n");
    this.written = lines.pop() ?? "";
    for (const line of lines) this.control.fromShim(line);
    if (this.state === "cut") {
      LOGGER.error({ detail: "the child was let go before the write", bytes: text.length, holder_pid: this.pid ?? -1 }, "the SDK wrote to a vendor child this shim let go; the write is dropped");
      done();
      return;
    }
    this.connected.then(
      () => this.conn?.write(text, done),
      (err: unknown) => done(err instanceof Error ? err : new Error(String(err))),
    );
  }

  /** The SDK ended the child's stdin: close our end, unless the child is no longer ours. */
  private endInput(done: (err?: Error | null) => void): void {
    if (this.state === "cut") {
      done();
      return;
    }
    this.connected.then(
      () => {
        this.conn?.end();
        done();
      },
      () => done(),
    );
  }

  /** The holder ended our reading: the detach we asked for, or the child's own end. */
  private streamEnded(conn: net.Socket): void {
    if (this.endedForCut !== undefined) {
      this.endedForCut();
      this.endedForCut = undefined;
      return;
    }
    if (this.state === "cut" || this.state === "ended") return;
    if (!fs.existsSync(this.files.exitFile) && !conn.destroyed && !this.stdin.writableEnded) {
      // A DETACH TAKEN AFTER `cut` GAVE UP ON IT. The child still runs and its
      // holder waits for a client, which this shim is again.
      LOGGER.info({ holder_pid: this.pid ?? -1 }, "the holder took a detach this shim had given up on; it joins the child again");
      conn.end();
      connect(this.files.socket).then(
        (again) => this.adopt(again),
        (err: unknown) => {
          LOGGER.error({ cause: err, holder_pid: this.pid ?? -1 }, "the vendor child could not be joined again");
          this.childEnded();
        },
      );
      return;
    }
    conn.end();
    this.childEnded();
  }

  /** The child is gone: say how it ended, as its holder wrote it. */
  private childEnded(): void {
    let code: number | null = null;
    let name: NodeJS.Signals | null;
    try {
      const exit = JSON.parse(fs.readFileSync(this.files.exitFile, "utf8")) as { code?: number; signal?: number };
      code = exit.code ?? null;
      name = exit.signal === undefined ? null : signalName(exit.signal);
    } catch (err) {
      name = "SIGKILL";
      if (!this.killed) {
        LOGGER.error({ cause: err, holder_pid: this.pid ?? -1 }, "the holder went away without saying how the vendor child ended; whatever is left of both is killed");
      }
      // THE HOLDER DIED FIRST, so nothing owns its child now.
      if (this.pid !== undefined) signal(-this.pid, "SIGKILL");
    }
    this.finish(code, name);
  }

  private finish(code: number | null, name: NodeJS.Signals | null): void {
    if (this.state === "ended") return;
    // A HELD CHILD THAT ENDED still said what it said.
    this.state = "live";
    this.deliver();
    this.state = "ended";
    this.stderrWatch?.close();
    this.readStderr();
    this.stderr.end();
    this.exitCode = code;
    this.signalCode = name;
    this.stdout.end();
    for (const file of [this.files.socket, this.files.exitFile, this.files.stderrFile]) fs.rmSync(file, { force: true });
    this.emit("exit", code, name);
  }

  private watchStderr(): void {
    this.stderrWatch = fs.watch(this.files.stderrFile, { persistent: false }, () => this.readStderr());
    this.readStderr();
  }

  /** Read whatever the child wrote to its stderr since the last read. */
  private readStderr(): void {
    let fd: number;
    try {
      fd = fs.openSync(this.files.stderrFile, "r");
    } catch (err) {
      LOGGER.error({ cause: err, file: this.files.stderrFile }, "the vendor child's stderr file could not be read");
      return;
    }
    try {
      const length = fs.fstatSync(fd).size - this.stderrRead;
      if (length <= 0) return;
      const chunk = Buffer.alloc(length);
      const read = fs.readSync(fd, chunk, 0, length, this.stderrRead);
      this.stderrRead += read;
      this.stderr.write(chunk.subarray(0, read));
    } finally {
      fs.closeSync(fd);
    }
  }
}

/**
 * End a held child no shim holds any more, so no second vendor process can
 * write its transcript: close its stdin, wait for it, and kill it if it
 * outlives {@link LEFTOVER_EXIT_BOUND_MS}. Answers whether one was running.
 *
 * THE CALLER HOLDS THE WORKSPACE LOCK, so the shim that had this child is gone
 * and nothing else may attach to it.
 */
export async function endLeftoverChild(ref: HeldChildRef, boundMs: number = LEFTOVER_EXIT_BOUND_MS): Promise<boolean> {
  const startedMs = performance.now();
  let found = false;
  for (;;) {
    let conn: net.Socket;
    try {
      conn = await connect(ref.socket);
    } catch (err) {
      const code = (err as NodeJS.ErrnoException).code;
      if (code !== "ENOENT" && code !== "ECONNREFUSED") throw err;
      break;
    }
    // CONNECTING AND CLOSING ENDS ITS STDIN. A holder whose last client closed
    // already did, and refuses this one; either way it is on its way out.
    found = true;
    conn.on("error", () => undefined);
    conn.resume();
    conn.end();
    if (performance.now() - startedMs > boundMs) {
      LOGGER.error({ detail: "the holder still answers on its socket past the bound", holder_pid: ref.holderPid, bound_ms: boundMs }, "a leftover vendor child did not end once its stdin closed; it is killed");
      signal(-ref.holderPid, "SIGKILL");
      break;
    }
    await new Promise((resolve) => setTimeout(resolve, LEFTOVER_POLL_MS));
  }
  for (const file of [ref.socket, ref.exitFile, ref.stderrFile]) fs.rmSync(file, { force: true });
  if (found) {
    LOGGER.info({ holder_pid: ref.holderPid, waited_ms: Math.round(performance.now() - startedMs) }, "a vendor child a dead shim left behind is ended");
  }
  return found;
}
