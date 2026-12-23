// test-rename.mjs — the cases of scripts/rename/rename.mjs, run by
// test-rename.sh. Each case prints `ok NAME` or `not ok NAME: why`.
// No git runs: a case's tree is a directory of its own, moved with the
// filesystem.

import { existsSync, mkdirSync, mkdtempSync, readFileSync, readlinkSync, renameSync, rmSync, symlinkSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { learnLine, learnPath, matchCase, productContext, productLine, run } from "./rename.mjs";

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

// ---- product: the elisp names of a tree ----
const ELISP_TREE = {
  "lisp/core.el": "(defun agent-repl-send (ws) (agent-repl--log ws))\n(make-temp-file \"agent-repl-capture-x\")\n(f \"agent-repl-0054899b8c24-emacs-9A8fUl\")\n(g \"agent-repl-install\")\n",
  "skills/agent-repl-install/SKILL.md": "the skill\n",
  "src/agent-repl-hooks.ts": "export {}\n",
  "lisp/hooks.el": "(make-temp-file \"agent-repl-hooks\")\n",
  "bin/thing": null,
};
const context = productContext(Object.keys(ELISP_TREE), (path) => ELISP_TREE[path]);
check("product takes a defined function as an elisp name", context.elisp.has("agent-repl-send"), true);
check("product takes a private name as an elisp name", context.elisp.has("agent-repl--log"), true);
check("product never takes a directory's name as an elisp name", context.elisp.has("agent-repl-install"), false);
check("product never takes a file's name as an elisp name", context.elisp.has("agent-repl-hooks"), false);
check("product never takes a capture's name as an elisp name", context.elisp.has("agent-repl-capture-x"), false);
check("product never takes a log file's name as an elisp name", context.elisp.has("agent-repl-0054899b8c24-emacs-9A8fUl"), false);

// ---- product: lines ----
for (const [name, path, line, want] of [
  ["product renames the command", "a.go", "run `agent-repld workspace list`", "run `zettel workspace list`"],
  ["product renames an import of the daemon's module", "a.go", 'import "agent-repld/internal/feed"', 'import "zettel/daemon/internal/feed"'],
  ["product renames a link-time symbol of the daemon's module", "a.sh", "-X agent-repld/internal/checkout.builtFrom=x", "-X zettel/daemon/internal/checkout.builtFrom=x"],
  ["product renames the daemon's module after an escaped tab", "a.ts", '"ok  \\tagent-repld/internal/feed"', '"ok  \\tzettel/daemon/internal/feed"'],
  ["product renames the daemon's module in go.mod", "daemon/go.mod", "module agent-repld", "module zettel/daemon"],
  ["product renames a replaced daemon module in go.mod", "e2e/go.mod", "replace agent-repld => ../daemon", "replace zettel/daemon => ../daemon"],
  ["product renames the daemon's coverage entry", "testrun/coverage-baseline.json", '    "agent-repld": {', '    "zettel/daemon": {'],
  ["product keeps a source path under the command's directory a path", "a.md", "cmd/agent-repld/main.go", "cmd/zettel/main.go"],
  ["product capitalizes the name in a message", "a.go", 'return "agent-repl could not start"', 'return "Zettel could not start"'],
  ["product capitalizes the name's possessive in a message", "a.ts", '"a call of agent-repl\'s own tool"', '"a call of Zettel\'s own tool"'],
  ["product capitalizes the name ending a message", "a.ts", 'it("a message from agent-repl", f)', 'it("a message from Zettel", f)'],
  ["product keeps a name alone in its quotes an identifier", "a.go", 'name := "agent-repl"', 'name := "zettel"'],
  ["product corrects the article", "a.md", "an agent-repl workspace", "a Zettel workspace"],
  ["product renames the daemon's module after an escaped newline", "a_test.go", '"\\nagent-repld/internal/x.f"', '"\\nzettel/daemon/internal/x.f"'],
  ["product keeps a configuration value an identifier", "scrape.yml", "  - job_name: agent-repl", "  - job_name: zettel"],
  ["product renames the feature after!", "config.el", "(after! agent-repl", "(after! zettel-workspace"],
  ["product renames the elisp command's definition", "a.el", "(defun agent-repl ()", "(defun zettel-workspace ()"],
  ["product renames a call of the elisp command", "a.el", "      (agent-repl))", "      (zettel-workspace))"],
  ["product keeps a commit scope the product's name", "a.el", '"feat(agent-repl): x"', '"feat(zettel): x"'],
  ["product renames the command in a path", "a.sh", "daemon/bin/agent-repld --serve", "daemon/bin/zettel --serve"],
  ["product renames the command's own documents", "a.md", "see agent-repld-api.md", "see zettel-api.md"],
  ["product renames an elisp name", "a.go", "(agent-repl-send ws)", "(zettel-workspace-send ws)"],
  ["product renames a private elisp name", "a.el", "(agent-repl--log ws)", "(zettel-workspace--log ws)"],
  ["product renames a private elisp name no file of the tree holds", "a.md", "`agent-repl--gone`", "`zettel-workspace--gone`"],
  ["product renames the private prefix", "a.sh", "'\\(agent-repl--(log|info)'", "'\\(zettel-workspace--(log|info)'"],
  ["product renames the prefix a name is interned from", "a.el", '(intern (format "agent-repl-%s-%s" a b))', '(intern (format "zettel-workspace-%s-%s" a b))'],
  ["product renames the customization group's prefix", "a.el", '  :prefix "agent-repl-")', '  :prefix "zettel-workspace-")'],
  ["product renames a log file's prefix plainly", "a.el", '(format "agent-repl-%s-emacs-" id)', '(format "zettel-%s-emacs-" id)'],
  ["product renames a log file's prefix plainly in Go", "a.go", 'prefix := "agent-repl-" + id', 'prefix := "zettel-" + id'],
  ["product renames a skill plainly", "a.md", "the `agent-repl-install` skill", "the `zettel-install` skill"],
  ["product renames a name no .el file holds plainly", "a.go", '"agent-repl-wifi"', '"zettel-wifi"'],
  ["product renames a feature symbol", "a.el", "(require 'agent-repl)", "(require 'zettel-workspace)"],
  ["product renames the customization group", "a.el", "(defgroup agent-repl nil", "(defgroup zettel-workspace nil"],
  ["product renames the data directory's setting", "a.el", "(defcustom agent-repl-zettel-directory \"~/zettel/\"", "(defcustom zettel-directory \"~/zettel/\""],
  ["product renames the elisp's manifest system", "a.json", '"system": "agent-repl-emacs",', '"system": "zettel-workspace-emacs",'],
  ["product renames the name in prose", "a.md", "When agent-repl starts, it reads", "When Zettel starts, it reads"],
  ["product renames the name closing a sentence", "a.md", "This is agent-repl.", "This is Zettel."],
  ["product renames the name in a comment", "a.go", "// agent-repl owns the socket", "// Zettel owns the socket"],
  ["product keeps the name lower in code", "a.go", 'name := "agent-repl"', 'name := "zettel"'],
  ["product keeps the name lower in backticks", "a.md", "the `agent-repl` directory", "the `zettel` directory"],
  ["product keeps the name lower in a path", "a.md", "see ~/.cache/agent-repl/sock", "see ~/.cache/zettel/sock"],
  ["product keeps the name lower before a file suffix", "a.md", "writes agent-repl.log there", "writes zettel.log there"],
  ["product renames a name with a prefix of its own", "a.el", '(format "doom-agent-repl-%d" uid)', '(format "doom-zettel-%d" uid)'],
  ["product renames the package", "a.proto", "package agentrepl.v1;", "package zettel.v1;"],
  ["product renames a Go alias", "a.go", "agentreplv1.WorkspaceRef", "zettelv1.WorkspaceRef"],
  ["product renames a type", "a.ts", "new AgentReplClient()", "new ZettelClient()"],
  ["product renames a camel-case local", "a.ts", "const agentReplStateDir = x", "const zettelStateDir = x"],
  ["product renames an env variable", "a.sh", "AGENT_REPL_STATE_DIR=/x", "ZETTEL_STATE_DIR=/x"],
  ["product renames a snake-case name", "a.sh", "test-agent_repl_workspace.sh", "test-zettel_workspace.sh"],
  ["product renames the launchd label", "a.go", '"com.agentrepl.shim-store"', '"com.zettel.shim-store"'],
  ["product renames the spaced name", "a.md", "the Agent REPL window", "the Zettel window"],
  ["product renames the capitalized hyphenated name", "a.el", '"Agent-Repl"', '"Zettel"'],
  ["product renames the meta marker", "a.ts", "<!--agent-repl:meta-->", "<!--zettel:meta-->"],
  ["product leaves a line without the name alone", "a.go", "nothing to see", "nothing to see"],
]) {
  check(name, productLine(line, path, context), want);
}

// ---- product: a second run ----
for (const line of ["(zettel-workspace-send ws)", "run `zettel workspace list`", "When Zettel starts", "ZETTEL_STATE_DIR=/x"]) {
  check(`product changes nothing in ${JSON.stringify(line)}`, productLine(line, "a.md", context), line);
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

// ---- run: the product pass over a tree, with a symbolic link ----
withTree({ "skills/agent-repl-help/SKILL.md": "agent-repld help\n", "lisp/a.el": "(defun agent-repl-go ())\n", "doc.md": "call `agent-repl-go`\n" }, (root) => {
  symlinkSync("../skills/agent-repl-help", join(root, "link"));
  const files = ["skills/agent-repl-help/SKILL.md", "lisp/a.el", "doc.md", "link"];
  const moves = [];
  const result = run("product", root, false, fsTree(root, files, moves));
  check("product run rewrites text by the tree's elisp names", readFileSync(join(root, "doc.md"), "utf8"), "call `zettel-workspace-go`\n");
  check("product run retargets a symbolic link", readlinkSync(join(root, "link")), "../skills/zettel-help");
  check("product run moves a renamed directory's file", moves.join(","), "skills/agent-repl-help/SKILL.md>skills/zettel-help/SKILL.md");
  check("product run reports the link among the changed", result.changed.includes("link"), true);
});

withTree({ "agent-repl/scripts/rename/map.mjs": "agent-repl stays in the tool\n", "agent-repl/a.go": "// x\n" }, (root) => {
  const moves = [];
  run("product", root, false, fsTree(root, ["agent-repl/scripts/rename/map.mjs", "agent-repl/a.go"], moves));
  check("product run moves a protected file with its directory", existsSync(join(root, "zettel/scripts/rename/map.mjs")), true);
  check("product run leaves a protected file's text alone", readFileSync(join(root, "zettel/scripts/rename/map.mjs"), "utf8"), "agent-repl stays in the tool\n");
});

withTree({ "lisp/a.el": "(cl-defstruct agent-repl-thing a)\n(make-agent-repl-thing)\n(agent-repl-rpc-daemon-health)\n(format \"agent-repl-0123456789ab-emacs-X1\")\n" }, (root) => {
  run("product", root, false, fsTree(root, ["lisp/a.el"], []));
  check("product renames a structure's constructor, and a name holding a runtime's name, but no log file's", readFileSync(join(root, "lisp/a.el"), "utf8"),
    "(cl-defstruct zettel-workspace-thing a)\n(make-zettel-workspace-thing)\n(zettel-workspace-rpc-daemon-health)\n(format \"zettel-0123456789ab-emacs-X1\")\n");
});

withTree({}, (root) => {
  const result = run("learn", root, false, fsTree(root, ["gone/file.go"], []));
  check("a tracked path with no file is skipped", result.changed.length, 0);
});

process.exit(failed === 0 ? 0 : 1);
