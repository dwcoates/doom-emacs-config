/**
 * A child bubble's head as every fixture spells one: an open child named
 * `fix-flaky` and thinking, whose name selects `ws-child`, landing into
 * `main (doom)`, opened at STARTEDATMS. A fixture edits the init it is handed for any other
 * standing or target.
 */
import type { MessageInitShape } from "@bufbuild/protobuf";
import type { FeedChildHeadSchema } from "../../../proto/gen/ts/frontend/v1/feed_pb";

export function childHeadInit(startedAtMs: bigint): MessageInitShape<typeof FeedChildHeadSchema> {
  return {
    mark: { arm: { name: "thinking" } },
    name: { text: "fix-flaky", select: { target: { id: "ws-child", dir: "/w/child" } } },
    target: { text: "main (doom)" },
    standing: { standing: { case: "open", value: {} } },
    runtime: { startedAtMs },
  };
}
