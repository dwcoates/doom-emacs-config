/**
 * engine/response-wait.ts — whether the vendor's servers have answered the
 * turn's current request (conversation.v1 SessionResponseWait).
 *
 * A turn sends the vendor API one request per model call: the prompt's own,
 * then one more after each round of tool calls, carrying their results. The
 * request is AWAITING from the moment the vendor is handed what it sends until
 * the first event of its streamed response (`message_start`) arrives, and
 * ANSWERED from then until the next request goes out. The daemon draws an
 * awaiting request as waiting on the vendor, never as the model thinking.
 *
 * Only the main agent's requests move the level: a subagent's frames name the
 * call that spawned it, and its requests are its own. The shim's keep-alive is
 * never told here (the caller filters it), so it never moves the level either.
 * A request the vendor retries stays awaiting, since a retry sends no response
 * event.
 */
import { spawningCallOfMessage } from "../convert/fold-context.js";
import type { SdkMessage } from "../sdk/types.js";

/** Told each change of the level: the turn it is about, and whether its request awaits the vendor. */
export type ResponseWaitPublisher = (turn: string, awaiting: boolean) => void;

/** What one SDK message says about the main agent's current request. */
export type RequestEdge = "answered" | "resent";

/**
 * The edge MESSAGE marks for the main agent's request, or undefined when it
 * marks none: `answered` for the first event of a streamed response, `resent`
 * for the tool results the vendor sends back in its next request.
 */
export function requestEdgeOf(message: SdkMessage): RequestEdge | undefined {
  if (spawningCallOfMessage(message) !== undefined) return undefined;
  if (message.type === "stream_event") {
    return (message.event as { type?: unknown }).type === "message_start" ? "answered" : undefined;
  }
  if (message.type === "user") {
    const content = (message.message as { content?: unknown }).content;
    if (!Array.isArray(content)) return undefined;
    return content.some((block) => (block as { type?: unknown }).type === "tool_result") ? "resent" : undefined;
  }
  return undefined;
}

export class ResponseWait {
  /** The turn the level is about and whether its request awaits; undefined while no turn of the shim's runs. */
  private current: { readonly turn: string; awaiting: boolean } | undefined;

  constructor(private readonly publish: ResponseWaitPublisher) {}

  /**
   * TURN's prompt was handed to the vendor. A turn's first send starts its
   * wait; a prompt joining a turn already waiting or answering changes
   * nothing, since it rides the turn's next request.
   */
  promptSent(turn: string): void {
    if (this.current?.turn === turn) return;
    this.set(turn, true);
  }

  /** MESSAGE arrived while TURN runs: moves the level when it marks the main agent's request. */
  heard(turn: string, message: SdkMessage): void {
    const edge = requestEdgeOf(message);
    if (edge === undefined) return;
    this.set(turn, edge === "resent");
  }

  /** The turn ended: its request ended with it, and nothing is stated. */
  turnEnded(): void {
    this.current = undefined;
  }

  private set(turn: string, awaiting: boolean): void {
    if (this.current?.turn === turn && this.current.awaiting === awaiting) return;
    this.current = { turn, awaiting };
    this.publish(turn, awaiting);
  }

  /** The state a detaching shim hands over (engine/carry.ts). */
  carry() {
    return { current: this.current };
  }

  /** Take over the state {@link carry} answered in the shim before this one. */
  adopt(carried: ReturnType<ResponseWait["carry"]>): void {
    ({ current: this.current } = carried);
  }
}
