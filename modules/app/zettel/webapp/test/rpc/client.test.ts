import { describe, expect, it } from "vitest";
import { create } from "@bufbuild/protobuf";
import { createRouterTransport } from "@connectrpc/connect";
import { Zettel } from "../../../proto/gen/ts/zettel/v1/service_pb";
import { OpenExternalResponseSchema } from "../../../proto/gen/ts/zettel/v1/endpoint_open_external_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { createZettelClient } from "../../src/rpc/client.js";

describe("createZettelClient", () => {
  it("exposes a verb from the generated service", () => {
    const client = createZettelClient(createRouterTransport(() => {}));
    expect(typeof client.openExternal).toBe("function");
  });

  it("exposes a stream from the generated service", () => {
    const client = createZettelClient(createRouterTransport(() => {}));
    expect(typeof client.watchFooter).toBe("function");
  });

  it("carries a generated message through a call, which pins ONE protobuf runtime", async () => {
    // ARRANGE: a descriptor identity mismatch between the generated code's
    // @bufbuild/protobuf copy and the connect packages' would fail exactly
    // here, which is what this asserts.
    const transport = createRouterTransport(({ service }) => {
      service(Zettel, {
        openExternal: () =>
          create(OpenExternalResponseSchema, { result: { case: "success", value: {} } }),
      });
    });
    const client = createZettelClient(transport);
    // ACT
    const response = await client.openExternal({
      workspace: create(WorkspaceRefSchema, { id: "ws-1", dir: "/w" }),
      url: "https://example.test",
    });
    // ASSERT
    expect(response.result.case).toBe("success");
  });

  it("round-trips a nested generated message the router echoed", async () => {
    const transport = createRouterTransport(({ service }) => {
      service(Zettel, {
        openExternal: (req) =>
          create(OpenExternalResponseSchema, {
            result: { case: req.url === "https://example.test" ? "success" : "error", value: {} },
          }),
      });
    });
    const client = createZettelClient(transport);
    const response = await client.openExternal({
      workspace: create(WorkspaceRefSchema, { id: "ws-1", dir: "/w" }),
      url: "ftp://nope",
    });
    expect(response.result.case).toBe("error");
  });
});
