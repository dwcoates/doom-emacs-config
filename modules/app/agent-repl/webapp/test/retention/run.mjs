#!/usr/bin/env node
// run.mjs -- measure what each unloaded workspace page leaves behind in the
// host's web content process (the page-retention program; serve.ts says why).
//
//   node test/retention/run.mjs [--rounds N] [--pages N] [--rows N]
//        [--kinds a,b,c] [--sample-every N] [--dwell S] [--settle S]
//        [--out FILE]
//
// It builds the production bundle into a temporary directory, serves it with
// the scripted daemon (serve.ts), compiles and runs WebRetention.swift against
// it, and prints each footprint category's fitted bytes per load (footprint.ts).
// The raw samples go to --out as JSON lines. Run it from webapp/.
import { spawn, spawnSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync, writeFileSync, createWriteStream } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { parseArgs } from "node:util";
import { build, createServer } from "vite";

const here = fileURLToPath(new URL(".", import.meta.url));
const webapp = fileURLToPath(new URL("../..", import.meta.url));

const { values: args } = parseArgs({
  options: {
    rounds: { type: "string", default: "60" },
    pages: { type: "string", default: "4" },
    rows: { type: "string", default: "80" },
    kinds: { type: "string", default: "" },
    "sample-every": { type: "string", default: "10" },
    dwell: { type: "string", default: "0.5" },
    settle: { type: "string", default: "3" },
    // Bounds the host's start and each page's ensure-to-drawn. MEASURED
    // 2026-12-14 in this program: a page of 300 rows drew in 0.34-0.36s, the
    // host started in 0.22-0.23s. Three times the worst.
    "drawn-bound": { type: "string", default: "1.1" },
    out: { type: "string", default: "" },
  },
});

const scratch = mkdtempSync(join(tmpdir(), "agent-repl-retention-"));
const bundle = join(scratch, "bundle");

await build({ root: webapp, configFile: join(webapp, "vite.config.ts"), logLevel: "warn", build: { outDir: bundle, emptyOutDir: true } });

const vite = await createServer({ root: webapp, configFile: join(webapp, "vite.config.ts"), server: { middlewareMode: true }, logLevel: "warn" });
const serve = await vite.ssrLoadModule(join(here, "serve.ts"));
const footprint = await vite.ssrLoadModule(join(here, "footprint.ts"));
const webappBuild = serve.bundleBuildOf(readFileSync(join(bundle, "index.html"), "utf8"));

const pageCount = Number(args.pages);
const workspaces = Array.from({ length: pageCount + 1 }, (_, i) => `rt${i}`);
const kinds = args.kinds === "" ? [...serve.RETENTION_ROW_KINDS] : serve.parseRowKinds(args.kinds);
const server = await serve.startRetentionServer({ bundle, webappBuild, workspaces, kinds, rows: Number(args.rows) });

const plan = {
  hostUrl: server.hostUrl,
  resident: server.pages[0],
  cycled: server.pages.slice(1),
  rounds: Number(args.rounds),
  sampleEvery: Number(args["sample-every"]),
  dwellSeconds: Number(args.dwell),
  settleSeconds: Number(args.settle),
  drawnBoundSeconds: Number(args["drawn-bound"]),
};
const planFile = join(scratch, "plan.json");
writeFileSync(planFile, JSON.stringify(plan));

const binary = join(scratch, "WebRetention");
const compiled = spawnSync("swiftc", ["-O", "-o", binary, join(here, "WebRetention.swift")], { stdio: "inherit" });
if (compiled.status !== 0) throw new Error(`retention: swiftc exited ${compiled.status}`);

console.error(`retention: build ${webappBuild}, kinds ${kinds.join(",")}, ${args.rows} rows, ${plan.rounds} rounds over ${pageCount} pages`);
const rounds = [];
const raw = args.out === "" ? null : createWriteStream(args.out);
const child = spawn(binary, [planFile], { stdio: ["ignore", "pipe", "inherit"] });
let pending = "";
child.stdout.on("data", (chunk) => {
  pending += chunk.toString();
  let nl;
  while ((nl = pending.indexOf("\n")) >= 0) {
    const line = pending.slice(0, nl);
    pending = pending.slice(nl + 1);
    if (line === "") continue;
    raw?.write(line + "\n");
    const sample = JSON.parse(line);
    const parsed = footprint.parseFootprint(sample.report, sample.pid);
    rounds.push({ loads: sample.loads, sample: parsed });
    console.error(`retention: round ${sample.round}, ${sample.loads} loads, footprint ${(parsed.footprint / 1048576).toFixed(1)} MB, slowest draw ${sample.drawnMaxSeconds.toFixed(2)}s`);
  }
});
const code = await new Promise((resolve) => child.on("exit", resolve));
raw?.end();
const problems = server.problems();
for (const line of problems) console.error(`retention: logged ${line}`);
await server.stop();
await vite.close();
rmSync(scratch, { recursive: true, force: true });
if (code !== 0) throw new Error(`retention: WebRetention exited ${code}`);
// The first sample is the resident page alone; the fit reads the cycled rounds.
console.log(footprint.formatRetention(footprint.fitRetention(rounds.slice(1))));
