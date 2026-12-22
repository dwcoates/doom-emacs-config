/**
 * The held vendor child over the REAL holder binary and a real child process:
 * what test/sdk/held-child.test.ts plays, met by the binary it plays.
 *
 * The child is a small script speaking the vendor's shape (one JSON line per
 * line), so no vendor is involved.
 */
import { once } from "node:events";
import fs from "node:fs";
import path from "node:path";
import { tmpdir } from "node:os";
import { createInterface } from "node:readline";
import type { SpawnOptions } from "@anthropic-ai/claude-agent-sdk";
import { afterEach, beforeAll, beforeEach, describe, expect, it } from "vitest";
import { barrierToken, HeldChild, heldChildRecord, HOLDER_BIN_ENV, holderPlace, signal, type HeldChildCut, type HeldChildRef } from "../../src/sdk/held-child.js";
import { configureLog } from "../../src/log.js";
import { VENDOR_HOLDER_BINARY } from "../integration-support/harness.js";
import { testTempDir } from "../temp-dir.js";

/** Answers each line it is told, and does what `do` asks. Ends with code 3 once its stdin ends. */
const CHILD = `
import { createInterface } from "node:readline";
const say = (line) => process.stdout.write(JSON.stringify(line) + "\\n");
createInterface({ input: process.stdin }).on("line", (text) => {
  const line = JSON.parse(text);
  if (line.do === "count") for (let n = 0; n < line.to; n++) say({ type: "count", n });
  if (line.do === "complain") process.stderr.write(line.text);
  say({ type: "did", what: line.do });
}).on("close", () => process.exit(3));
say({ type: "up" });
`;

/** Every line CHILD gives, as they come. */
class Lines {
  readonly all: Record<string, unknown>[] = [];
  private woken: (() => void)[] = [];

  constructor(child: HeldChild) {
    createInterface({ input: child.stdout }).on("line", (line) => {
      this.all.push(JSON.parse(line) as Record<string, unknown>);
      for (const wake of this.woken.splice(0)) wake();
    });
  }

  async until(check: (line: Record<string, unknown>) => boolean): Promise<void> {
    while (!this.all.some(check)) await new Promise<void>((resolve) => this.woken.push(resolve));
  }

  get counted(): number[] {
    return this.all.filter((line) => line["type"] === "count").map((line) => line["n"] as number);
  }
}

const did = (what: string) => (line: Record<string, unknown>) => line["type"] === "did" && line["what"] === what;

describe("a vendor child held by the real holder", () => {
  let dir: string;
  let started: HeldChildRef[];
  let before: string | undefined;

  // The held child runs in this process, so it logs here as it does in a shim.
  beforeAll(() => {
    // The run's own temporary root removes it: `testTempDir` is a case's.
    const logs = fs.mkdtempSync(path.join(tmpdir(), "hcl-"));
    configureLog({
      fd: fs.openSync(path.join(logs, "shim.log"), "a"),
      warningsFd: fs.openSync(path.join(logs, "warnings.log"), "a"),
      cwd: logs,
      workspaceId: "aaaa000011112222",
      agentReplSessionId: "held-child-integration",
    });
  });

  beforeEach(() => {
    before = process.env[HOLDER_BIN_ENV];
    process.env[HOLDER_BIN_ENV] = VENDOR_HOLDER_BINARY;
    dir = testTempDir("hci-");
    fs.writeFileSync(path.join(dir, "child.mjs"), CHILD);
    started = [];
  });

  afterEach(() => {
    if (before === undefined) delete process.env[HOLDER_BIN_ENV];
    else process.env[HOLDER_BIN_ENV] = before;
    // Whatever a failed case left: the holder's group is the holder and its child.
    for (const ref of started) signal(-ref.holderPid, "SIGKILL");
  });

  function options(): SpawnOptions {
    return {
      command: process.execPath,
      args: [path.join(dir, "child.mjs")],
      // The holder's own log is its default one, moved under this case.
      env: { ...process.env, XDG_CACHE_HOME: dir },
      signal: new AbortController().signal,
    };
  }

  async function start(): Promise<{ child: HeldChild; lines: Lines }> {
    const child = HeldChild.spawn(options(), holderPlace(dir, "aaaa000011112222"), (ref) => started.push(ref));
    const lines = new Lines(child);
    await lines.until((line) => line["type"] === "up");
    return { child, lines };
  }

  function tell(child: HeldChild, line: object): void {
    child.stdin.write(`${JSON.stringify(line)}\n`);
  }

  async function letGo(child: HeldChild, lines: Lines): Promise<HeldChildCut> {
    const token = child.hold();
    await lines.until((line) => barrierToken(line) === token);
    return child.cut();
  }

  it("runs between the child and the shim, line for line", async () => {
    const { child, lines } = await start();
    tell(child, { do: "count", to: 3 });
    await lines.until(did("count"));
    expect(lines.counted).toEqual([0, 1, 2]);
  });

  it("gives the next shim every line the first did not deliver, once", async () => {
    // Arrange: a child in the middle of more output than its pipe holds.
    const { child, lines } = await start();
    tell(child, { do: "count", to: 20_000 });
    await lines.until((line) => line["type"] === "count");

    // Act.
    const cut = await letGo(child, lines);
    const next = HeldChild.attach(options(), cut);
    const after = new Lines(next);
    await after.until(did("count"));

    // Assert.
    expect([...lines.counted, ...after.counted]).toEqual(Array.from({ length: 20_000 }, (_, n) => n));
  });

  it("carries what the next shim says to the same child", async () => {
    const { child, lines } = await start();
    const next = HeldChild.attach(options(), await letGo(child, lines));
    const after = new Lines(next);
    tell(next, { do: "greet" });
    await after.until(did("greet"));
    expect(after.all).toEqual([{ type: "did", what: "greet" }]);
  });

  it("gives the next shim the child's stderr from where the first stopped reading", async () => {
    // Arrange.
    const { child, lines } = await start();
    tell(child, { do: "complain", text: "first" });
    const [heard] = (await once(child.stderr, "data")) as [Buffer];
    const next = HeldChild.attach(options(), await letGo(child, lines));

    // Act.
    tell(next, { do: "complain", text: "second" });
    const [heardNext] = (await once(next.stderr, "data")) as [Buffer];

    // Assert.
    expect([heard.toString(), heardNext.toString()]).toEqual(["first", "second"]);
  });

  it("reports the child's own exit to the shim that has it then", async () => {
    const { child, lines } = await start();
    const next = HeldChild.attach(options(), await letGo(child, lines));
    next.stdin.end();
    expect(await once(next, "exit")).toEqual([3, null]);
  });

  it("ends the child when its shim closes its stdin without letting go", async () => {
    const { child } = await start();
    child.stdin.end();
    expect(await once(child, "exit")).toEqual([3, null]);
  });

  it("forwards a signal to the child", async () => {
    const { child } = await start();
    child.kill("SIGTERM");
    expect(await once(child, "exit")).toEqual([null, "SIGTERM"]);
  });

  it("ends the holder and the child at once on SIGKILL", async () => {
    const { child } = await start();
    child.kill("SIGKILL");
    expect(await once(child, "exit")).toEqual([null, "SIGKILL"]);
  });

  it("is found and ended by a shim that starts after its own is gone", async () => {
    // Arrange: let go, and nobody attaches.
    const { child, lines } = await start();
    const record = heldChildRecord(path.join(dir, "held.json"));
    record.keep((await letGo(child, lines)).child);

    // Act.
    await record.endLeftover();

    // Assert: the holder answers no signal, so it and its child are gone.
    expect(fs.existsSync(path.join(dir, "held.json"))).toBe(false);
    expect(fs.existsSync(started[0].socket)).toBe(false);
  });
});
