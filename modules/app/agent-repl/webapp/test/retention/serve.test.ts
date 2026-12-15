// @vitest-environment jsdom
import { create } from "@bufbuild/protobuf";
import { describe, expect, it } from "vitest";
import { ClientLogRequestSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_client_log_pb";
import { readWebappBuild } from "../../src/webapp-build";
import {
  bundleBuildOf,
  bundleFileFor,
  contentTypeOf,
  parseRowKinds,
  problemLine,
  RETENTION_ROW_KINDS,
  retentionFeed,
} from "./serve";

describe("parseRowKinds", () => {
  it("reads every kind named, in order, ignoring blanks", () => {
    // Act / Assert
    expect(parseRowKinds("code, image,,prompt")).toEqual(["code", "image", "prompt"]);
  });

  it("refuses an unknown kind by name", () => {
    // Act / Assert
    expect(() => parseRowKinds("code,canvas")).toThrow(/unknown row kind "canvas"/);
  });

  it("refuses a list naming no kind", () => {
    // Act / Assert
    expect(() => parseRowKinds(" , ")).toThrow(/no row kind named/);
  });
});

describe("retentionFeed", () => {
  it("cycles through the kinds for as many rows as asked", () => {
    // Act
    const rows = retentionFeed("rt1", ["prompt", "code"], 5);
    // Assert
    expect(rows.map((r) => (r.row.case === "activity" ? r.row.value.unit.case : r.row.case))).toEqual([
      "userPrompt",
      "simpleToolCall",
      "userPrompt",
      "simpleToolCall",
      "userPrompt",
    ]);
  });

  it("gives every row an id of its own, prefixed with the workspace", () => {
    // Act
    const ids = retentionFeed("rt1", [...RETENTION_ROW_KINDS], 26).map((r) => r.id?.value);
    // Assert
    expect(new Set(ids).size).toBe(26);
    expect(ids.every((id) => id?.startsWith("rt1-r"))).toBe(true);
  });

  it("keeps the rows in the order it built them", () => {
    // Act
    const keys = retentionFeed("rt2", ["response"], 4).map((r) => r.order?.key ?? "");
    // Assert
    expect(keys).toEqual([...keys].sort());
  });

  it("refuses a feed with no kinds", () => {
    // Act / Assert
    expect(() => retentionFeed("rt1", [], 3)).toThrow(/at least one row kind/);
  });
});

describe("contentTypeOf", () => {
  it.each([
    ["/b/index.html", "text/html; charset=utf-8"],
    ["/b/assets/index-x.js", "text/javascript; charset=utf-8"],
    ["/b/assets/a.WOFF2", "font/woff2"],
    ["/b/assets/blob.bin", "application/octet-stream"],
  ])("serves %s as %s", (path, type) => {
    // Act / Assert
    expect(contentTypeOf(path)).toBe(type);
  });
});

describe("bundleFileFor", () => {
  it("serves index.html for the root, whatever the query", () => {
    // Act / Assert
    expect(bundleFileFor("/b", "/?workspace=rt1&dir=%2Ftmp")).toBe("/b/index.html");
  });

  it("serves a named asset from the bundle", () => {
    // Act / Assert
    expect(bundleFileFor("/b", "/assets/index-x.js")).toBe("/b/assets/index-x.js");
  });

  it("keeps a dot-segment path inside the bundle, as the URL parser collapses it", () => {
    // Act / Assert
    expect(bundleFileFor("/b", "/assets/%2e%2e/%2e%2e/etc/passwd")).toBe("/b/etc/passwd");
  });

  it("refuses a path whose encoded slashes leave the bundle", () => {
    // Act / Assert
    expect(bundleFileFor("/b", "/assets/..%2f..%2f..%2fetc/passwd")).toBeNull();
  });
});

describe("problemLine", () => {
  const request = (level: "info" | "warn" | "error", source: "webhost" | "workspace") =>
    create(ClientLogRequestSchema, {
      source:
        source === "webhost"
          ? { case: "webhost", value: {} }
          : { case: "workspace", value: { id: "rt3", dir: "/tmp/rt3" } },
      record: { level: { case: level, value: {} }, operation: "op.x", message: "it broke" },
    });

  it("states a page's error with its workspace", () => {
    // Act / Assert
    expect(problemLine(request("error", "workspace"))).toBe("error rt3 op.x: it broke");
  });

  it("states the webhost's warning as the webhost's", () => {
    // Act / Assert
    expect(problemLine(request("warn", "webhost"))).toBe("warn webhost op.x: it broke");
  });

  it("leaves an info record out", () => {
    // Act / Assert
    expect(problemLine(request("info", "workspace"))).toBeNull();
  });

  it("leaves a request with no record out", () => {
    // Act / Assert
    expect(problemLine(create(ClientLogRequestSchema, {}))).toBeNull();
  });
});

describe("bundleBuildOf", () => {
  const html = `<!doctype html><html><head>
    <script type="module" crossorigin src="/assets/proto-1-Ab.js"></script>
    <script type="module" crossorigin src="/assets/index-C7oh5G3h.js"></script>
  </head><body></body></html>`;

  it("reads the entry script's hash, passing over the other scripts", () => {
    // Act / Assert
    expect(bundleBuildOf(html)).toBe("C7oh5G3h");
  });

  it("reads the same build the page reads off its own document", () => {
    // Arrange
    const doc = new DOMParser().parseFromString(html, "text/html");
    // Act / Assert
    expect(bundleBuildOf(html)).toBe(readWebappBuild(doc));
  });

  it("refuses an index.html naming no entry script", () => {
    // Act / Assert
    expect(() => bundleBuildOf('<script type="module" src="/assets/other.js"></script>')).toThrow(/no entry script/);
  });
});
