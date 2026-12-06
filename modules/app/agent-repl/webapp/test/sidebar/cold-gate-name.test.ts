// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import { RosterColdGateSchema } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import {
  COLD_GATED_NAME_CLASS,
  coldGatedOf,
  markColdGatedName,
  NONE_COLD_GATED,
  sameColdGated,
} from "../../src/sidebar/cold-gate-name.js";

describe("markColdGatedName", () => {
  it("adds the shared cold-gate class to the name", () => {
    const name = document.createElement("span");
    markColdGatedName(name);
    expect(name.classList.contains(COLD_GATED_NAME_CLASS)).toBe(true);
  });

  it("keeps the name's own classes", () => {
    const name = document.createElement("span");
    name.className = "name";
    markColdGatedName(name);
    expect([...name.classList]).toEqual(["name", COLD_GATED_NAME_CLASS]);
  });
});

describe("coldGatedOf", () => {
  it("names every workspace a standing gate is on", () => {
    const gates = ["w1", "w2"].map((id) => create(RosterColdGateSchema, { workspace: { id, dir: `/w/${id}` } }));
    expect([...coldGatedOf(gates, "gates")]).toEqual(["w1", "w2"]);
  });

  it("names none while no gate stands", () => {
    expect(coldGatedOf([], "gates").size).toBe(0);
  });

  it("refuses a gate that names no workspace as a malformed view", () => {
    expect(() => coldGatedOf([create(RosterColdGateSchema, {})], "gates")).toThrow(MalformedView);
  });
});

describe("sameColdGated", () => {
  it.each([
    { name: "the same workspaces in another order", a: ["w1", "w2"], b: ["w2", "w1"], want: true },
    { name: "neither naming any", a: [], b: [], want: true },
    { name: "one naming a workspace the other does not", a: ["w1"], b: ["w2"], want: false },
    { name: "one naming more", a: ["w1"], b: ["w1", "w2"], want: false },
  ])("answers $want for $name", ({ a, b, want }) => {
    expect(sameColdGated(new Set(a), new Set(b))).toBe(want);
  });
});

describe("NONE_COLD_GATED", () => {
  it("names no workspace", () => {
    expect(NONE_COLD_GATED.size).toBe(0);
  });
});
