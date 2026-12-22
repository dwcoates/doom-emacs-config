import { readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { create } from "@bufbuild/protobuf";
import { describe, expect, it } from "vitest";
import { catalogOption } from "../../src/convert/model-catalog.js";
import { conversationv1 } from "../../src/proto.js";

function option(name: string, resolved?: string): conversationv1.ModelOption {
  return create(conversationv1.ModelOptionSchema, {
    model: create(conversationv1.AgentModelSchema, { name }),
    ...(resolved === undefined
      ? {}
      : {
          capabilities: create(conversationv1.ModelCapabilitiesSchema, {
            resolvedModel: create(conversationv1.AgentModelSchema, { name: resolved }),
          }),
        }),
  });
}

describe("catalogOption", () => {
  const opus = option("opus", "claude-opus-5-5");
  const sonnet = option("sonnet", "claude-sonnet-5-5");
  const pinned = option("claude-opus-4-8");
  const catalog = [opus, sonnet, pinned];

  it.each([
    { name: "the row's value", model: "opus", want: opus },
    { name: "the row's resolved model", model: "claude-opus-5-5", want: opus },
    { name: "a row with no capability block, by its value", model: "claude-opus-4-8", want: pinned },
    { name: "no row", model: "claude-opus-4-5", want: undefined },
    { name: "an empty name", model: "", want: undefined },
  ])("finds $name", ({ model, want }) => {
    // Arrange: the catalog above.
    // Act.
    const found = catalogOption(catalog, model);
    // Assert.
    expect(found).toBe(want);
  });

  it("finds nothing in an empty catalog", () => {
    // Arrange, Act, Assert.
    expect(catalogOption([], "opus")).toBeUndefined();
  });

  it("is the session engine's one catalog lookup", () => {
    // Arrange.
    const source = readFileSync(
      join(dirname(fileURLToPath(import.meta.url)), "../../src/engine/session.ts"),
      "utf8",
    );
    // Act.
    const handRolled = source.match(/resolvedModel\?\.name\s*===|model\?\.name\s*===/g) ?? [];
    // Assert: every lookup of a model in the catalog goes through catalogOption.
    expect(handRolled).toEqual([]);
  });
});
