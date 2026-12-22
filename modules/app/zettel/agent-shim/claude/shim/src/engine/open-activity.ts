/**
 * engine/open-activity.ts — the main agent's items of the turn in flight that
 * have surfaced and not landed (conversation.v1 SessionStarted.open_activity).
 *
 * A daemon that attaches to this shim mid-turn was not there for a running
 * call's start, and no watch replays it, so the re-announcement states each
 * open item as the frame that surfaced it. Without it the daemon read a
 * nineteen-minute Bash call as the vendor gone silent (2026-12-01).
 *
 * KEYED BY THE TURN. Every item is held under the turn its row was produced
 * within, and a row of another turn starts the record afresh, so an item a
 * killed or interrupted turn never landed cannot outlive that turn: the
 * statement names only items of the turn the caller says is in flight.
 */
import { create } from "@bufbuild/protobuf";
import { conversationv1 } from "../proto.js";
import { activitySettled } from "./foreground.js";

export interface OpenItem {
  readonly activity: conversationv1.AgentActivity;
  readonly surfacedAtMs: number;
}

export class OpenActivity {
  /** The turn the items below belong to; undefined before any row. */
  private turn: string | undefined;
  /** The open items by activity id, in the order they surfaced. */
  private items = new Map<string, OpenItem>();

  constructor(private readonly nowMs: () => number) {}

  /**
   * One of the main agent's activity frames, produced within TURN. A frame
   * produced outside any turn opens nothing.
   */
  note(turn: string | undefined, activity: conversationv1.AgentActivity): void {
    if (turn === undefined || turn === "") return;
    if (this.turn !== turn) {
      this.items.clear();
      this.turn = turn;
    }
    const id = activity.activityId?.value ?? "";
    if (id === "") return;
    if (activitySettled(activity.item)) {
      this.items.delete(id);
      return;
    }
    if (this.items.has(id)) return;
    this.items.set(id, { activity, surfacedAtMs: this.nowMs() });
  }

  /** The items open in TURN, the turn in flight, in the order they surfaced. */
  open(turn: string | undefined): conversationv1.SessionOpenActivity[] {
    if (turn === undefined || turn !== this.turn) return [];
    return [...this.items.values()].map((item) =>
      create(conversationv1.SessionOpenActivitySchema, {
        activity: item.activity,
        surfacedAtMs: BigInt(item.surfacedAtMs),
      }),
    );
  }

  /** The state a detaching shim hands over (engine/carry.ts). */
  carry() {
    return { turn: this.turn, items: this.items };
  }

  /** Take over the state {@link carry} answered in the shim before this one. */
  adopt(carried: ReturnType<OpenActivity["carry"]>): void {
    ({ turn: this.turn, items: this.items } = carried);
  }
}
