import { describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import { FeedChildHeadSchema } from "../../../proto/gen/ts/frontend/v1/feed_pb";
import { childHeadInit } from "./child-init.js";

describe("childHeadInit", () => {
  it("spells an open thinking child whose name selects it, landing into the main workspace", () => {
    const head = create(FeedChildHeadSchema, childHeadInit(7n));
    expect([
      head.mark?.arm?.name,
      head.name?.text,
      head.name?.select?.target?.id,
      head.target?.text,
      head.standing?.standing.case,
      head.runtime?.startedAtMs,
    ]).toEqual(["thinking", "fix-flaky", "ws-child", "main (doom)", "open", 7n]);
  });
});
