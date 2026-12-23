/**
 * The generated Zettel client, and the one place it is constructed.
 *
 * Every verb the webapp calls and every stream it watches goes through this
 * type. It is threaded on the AppContext rather than imported as a singleton
 * because the graceful-rollout path REPLACES it: WatchWebWorkspace's
 * `transferred` push means the page adopts a new daemon, and a module holding
 * its own client would keep talking to the old one.
 */
import { createClient, type Client, type Transport } from "@connectrpc/connect";
import { Zettel } from "../../../proto/gen/ts/zettel/v1/service_pb";

/** Every Zettel verb and stream, typed from the generated service. */
export type ZettelClient = Client<typeof Zettel>;

/** Bind the generated service to a transport. */
export function createZettelClient(transport: Transport): ZettelClient {
  return createClient(Zettel, transport);
}
