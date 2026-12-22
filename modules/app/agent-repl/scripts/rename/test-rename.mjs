// test-rename.mjs — the cases of scripts/rename/rename.mjs, run by
// test-rename.sh. Each case prints `ok NAME` or `not ok NAME: why`.
// No git runs: a case's tree is a directory of its own, moved with the
// filesystem.

import { mkdirSync, mkdtempSync, readFileSync, renameSync, rmSync, writeFileSync, existsSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { learnLine, learnPath, matchCase, run } from "./rename.mjs";

let failed = 0;
function check(name, got, want) {
  if (got === want) {
    process.stdout.write(`ok ${name}\n`);
  } else {
    failed++;
    process.stdout.write(`not ok ${name}: got ${JSON.stringify(got)}, want ${JSON.stringify(want)}\n`);
  }
}

// ---- matchCase ----
for (const [name, matched, want] of [
  ["matchCase keeps lower case", "zettel", "learn"],
  ["matchCase keeps a capital", "Zettel", "Learn"],
  ["matchCase keeps all caps", "ZETTEL", "LEARN"],
]) {
  check(name, matchCase(matched, "learn"), want);
}

// ---- learn: what is renamed ----
for (const [name, line, want] of [
  ["learn renames the service's package", "package zettel.v1;", "package learn.v1;"],
  ["learn renames a Go alias", "zettelv1.NodeId", "learnv1.NodeId"],
  ["learn renames inside an identifier", "fakeZettel := newFakeZettel()", "fakeLearn := newFakeLearn()"],
  ["learn renames an env variable", "AGENT_REPL_ZETTEL_SOCKET", "AGENT_REPL_LEARN_SOCKET"],
  ["learn renames the module path", '"agentrepl/zettel/internal/graph"', '"agentrepl/learn/internal/graph"'],
  ["learn renames a member in code", "s.deps.Zettel.Thread(ctx, id)", "s.deps.Learn.Thread(ctx, id)"],
  ["learn renames a member on a line naming the launcher", "deployprogress.Zettel, deployprogress.Launcher,", "deployprogress.Learn, deployprogress.Launcher,"],
  ["learn renames a pointer type", "Zettel *Zettel", "Learn *Learn"],
  ["learn renames prose about the service", "// Zettel holds the graph.", "// Learn holds the graph."],
  ["learn renames the graph database beside the data directory", "~/zettel/zettel.db", "~/zettel/learn.db"],
  ["learn renames the database joined to the home", 'filepath.Join(home, "zettel", "zettel.db")', 'filepath.Join(home, "zettel", "learn.db")'],
  ["learn renames a service name beside a home lookup", 'resolveSocket("zettel", opts.s, os.UserHomeDir)', 'resolveSocket("learn", opts.s, os.UserHomeDir)'],
  ["learn renames the launchd label", "com.agentrepl.zettel", "com.agentrepl.learn"],
]) {
  check(name, learnLine(line), want);
}

// ---- learn: what keeps the name ----
for (const [name, line] of [
  ["learn keeps the app bundle", "open ~/Applications/Zettel.app"],
  ["learn keeps Zettel Emacs", "/Applications/Zettel Emacs.app/Contents/MacOS"],
  ["learn keeps zettel-emacs", "https://github.com/dwcoates/zettel-emacs.git"],
  ["learn keeps the emacs bundle id", 'ZETTEL_EMACS_BUNDLE_ID="app.zettel.emacs"'],
  ["learn keeps the launcher's label", 'LauncherLabel = "app.zettel.launcher"'],
  ["learn keeps the launcher's targets", "Sources/ZettelLauncher/main.swift"],
  ["learn keeps the launcher's executable", "Contents/MacOS/Zettel"],
  ["learn keeps the app in prose about a Focus", "a Focus silences Zettel"],
  ["learn keeps the app in prose about notifications", "Zettel is not allowed to post notifications"],
  ["learn keeps a daemon sender's heading", 'headed "Zettel Configuration Monitor"'],
  ["learn keeps the app's command in a permission manifest", '{"kind": "app_permission", "command": "zettel"}'],
  ["learn keeps the app's command asked for a permission", 'ran "zettel --request-notifications"'],
  ["learn keeps the data directory", "~/zettel/threads/<name>/"],
  ["learn keeps the threads' directory in any path", 'strings.Contains(dir, "/zettel/threads/t-")'],
  ["learn keeps the data directory joined to the home", 'filepath.Join(home, "zettel", "threads")'],
  ["learn keeps the data directory's setting", "agent-repl-zettel-directory"],
  ["learn keeps the zettel home in prose", "the zettel home, which is a container"],
  ["learn keeps the zettel home in a name", "func ensureZettelHome(ctx context.Context)"],
  ["learn keeps the zettel home's trigger", "workspaces_thread_lives_in_the_zettel_home_insert"],
  ["learn keeps the stored repository kind", 'RepositoryKindZettel RepositoryKind = "zettel"'],
  ["learn keeps the stored repository kind in SQL", "CHECK (kind IN ('git', 'zettel'))"],
  ["learn keeps the stored kind in an insert", "INSERT INTO repositories (id, kind) VALUES (?, 'zettel')"],
  ["learn keeps the rename's own names", "zettel-workspace- and zettel-learn-"],
  ["learn keeps Zettelkasten", "after a Zettelkasten"],
  ["learn leaves a line without the name alone", "nothing to see"],
]) {
  check(name, learnLine(line), line);
}

// ---- learn: paths ----
for (const [name, path, want] of [
  ["learn moves the service's directory", "modules/app/agent-repl/zettel/main.go", "modules/app/agent-repl/learn/main.go"],
  ["learn moves the proto file and its directory", "proto/src/zettel/v1/zettel.proto", "proto/src/learn/v1/learn.proto"],
  ["learn moves the client package", "daemon/internal/zettelclient/client.go", "daemon/internal/learnclient/client.go"],
  ["learn leaves the launcher's sources", "launcher/Sources/ZettelLauncher/Clicks.swift", "launcher/Sources/ZettelLauncher/Clicks.swift"],
]) {
  check(name, learnPath(path), want);
}

// ---- run: over a tree of files ----
// fsTree is a tree boundary with no git: the files are the ones named, and a
// path moves with the filesystem. It records each move.
function fsTree(root, files, moves) {
  return {
    files: () => files,
    move: (from, to) => {
      mkdirSync(dirname(join(root, to)), { recursive: true });
      renameSync(join(root, from), join(root, to));
      moves.push(`${from}>${to}`);
    },
  };
}

function withTree(files, body) {
  const root = mkdtempSync(join(tmpdir(), "rename-test-"));
  try {
    for (const [path, content] of Object.entries(files)) {
      mkdirSync(dirname(join(root, path)), { recursive: true });
      writeFileSync(join(root, path), content);
    }
    body(root);
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
}

const TREE = {
  "zettel/main.go": "package main // zettel serves zettel.v1\n",
  "launcher/Sources/Zettel/main.swift": "// the zettel service is not named here\n",
  "docs/investigations/old.md": "zettel was the feature\n",
  "proto/gen/go/zettel/v1/zettel.pb.go": "package zettelv1\n",
  "image.png": Buffer.from([0x7a, 0x65, 0x74, 0x74, 0x65, 0x6c, 0x00, 0x01]),
  "plain.txt": "nothing here\n",
};

withTree(TREE, (root) => {
  const moves = [];
  const first = run("learn", root, false, fsTree(root, Object.keys(TREE), moves));
  check("run rewrites a file's text", readFileSync(join(root, "learn/main.go"), "utf8"), "package main // learn serves learn.v1\n");
  check("run moves a renamed path", moves.join(","), "zettel/main.go>learn/main.go");
  check("run reports the changed files", first.changed.join(","), "zettel/main.go");
  check("run leaves the launcher alone", readFileSync(join(root, "launcher/Sources/Zettel/main.swift"), "utf8"), TREE["launcher/Sources/Zettel/main.swift"]);
  check("run leaves an investigation alone", readFileSync(join(root, "docs/investigations/old.md"), "utf8"), "zettel was the feature\n");
  check("run leaves generated bindings alone", existsSync(join(root, "proto/gen/go/zettel/v1/zettel.pb.go")), true);
  check("run leaves a binary file's bytes alone", readFileSync(join(root, "image.png")).equals(TREE["image.png"]), true);
  const again = run("learn", root, false, fsTree(root, ["learn/main.go", "plain.txt"], moves));
  check("a second run changes nothing", again.changed.length + again.moved.length, 0);
});

withTree(TREE, (root) => {
  const moves = [];
  const checked = run("learn", root, true, fsTree(root, Object.keys(TREE), moves));
  check("a check run names what would change", `${checked.changed.join(",")}|${checked.moved.length}`, "zettel/main.go|1");
  check("a check run writes nothing", readFileSync(join(root, "zettel/main.go"), "utf8"), TREE["zettel/main.go"]);
  check("a check run moves nothing", moves.length, 0);
});

withTree({}, (root) => {
  const result = run("learn", root, false, fsTree(root, ["gone/file.go"], []));
  check("a tracked path with no file is skipped", result.changed.length, 0);
});

process.exit(failed === 0 ? 0 : 1);
