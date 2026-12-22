/**
 * engine/sends.ts — which of the shim's sends each vendor turn answers.
 *
 * RULED 2026-09-28: A REPLY IS MATCHED TO THE SEND THAT CAUSED IT BY ID, NEVER
 * BY ARRIVAL ORDER. Every prompt the shim pushes into the vendor — a daemon's
 * StartTurn, the network-resume prompt, a re-delivery after a refused rewind,
 * the shim's own keep-alive — carries a client `uuid` the shim mints and
 * registers here BEFORE the push ({@link SendLedger.sent}). The vendor echoes
 * it (sdk.d.ts `user_message_uuid` / `user_message_uuids`) on the first reply
 * frames and the `result` of the turn that answers that send, and this ledger
 * attributes each vendor turn to the send whose uuid the echo names.
 *
 * WHY ARRIVAL ORDER WAS WRONG. The vendor runs turns no send asked for — a
 * background subagent's hand-back, a task notification — and it can start one
 * the instant before a send of the shim's lands in its queue. Matching by
 * arrival then charged the vendor's own turn to the send, closed the send's
 * turn on the vendor turn's result, and adopted the send's real answer as a
 * turn nobody started. The keep-alive paid for the same mistake first
 * (2026-09-23), and its stamp-and-echo was the fix this generalizes.
 *
 * THE RULES, one per shape of frame:
 *   - A frame that NAMES a send of ours (open, or retired within
 *     {@link RETIRED_SENDS_REMEMBERED}) makes the running vendor turn that
 *     send's. `user_message_uuid` is the send the frame answers; the list is
 *     the complete set the turn consumed, and the SDK's own binding rule is
 *     that a sender finds its uuid ANYWHERE in it — so when the single field
 *     is not ours, the last of ours in the list is the send answered. Any
 *     OTHER open send of ours the list names was consumed by this turn too,
 *     and is reported ABSORBED.
 *   - A send CONSUMED into a send's turn is that turn's from then on: a later
 *     frame naming it alone (the fold took the echo over) is the consuming
 *     send's turn going on, never its echo moving onto another send. Without
 *     this, a prompt folded into the running turn at a tool boundary read, on
 *     the turn's next frame, as the turn moving on, and the running turn was
 *     concluded with no answer while it went on to answer (doom, 2026-11-24,
 *     `de-opionize-pr-creation`, turn b2d76d07ac5146ef).
 *   - A uuid we never sent is an INVARIANT VIOLATION: it is recorded at ERROR
 *     every time a frame names it, and a frame naming nothing but such uuids
 *     is attributed to nothing. The ledger never guesses which send an
 *     unknown uuid "must" have meant.
 *   - An UNSTAMPED first reply (or a result with no reply ahead of it) opens a
 *     VENDOR-STARTED turn: the SDK stamps the first reply of every turn a
 *     stamped send started, so a turn whose first reply names nothing answers
 *     no send of ours. The session adopts it (engine/session.ts).
 *   - Unstamped frames AFTER a turn's first reply — later blocks, tool
 *     traffic, subagents — belong to the vendor turn already running: the SDK
 *     stamps once per frame kind per send.
 *   - A vendor-started turn that later NAMES a send of ours FOLDED that send
 *     in (sdk.d.ts: "the fold takes the echo over"). From that frame on the
 *     turn answers the send, and the vendor-started turn is reported ABSORBED
 *     so the session can conclude it.
 *   - A `result` ends the running vendor turn, whoever's it was.
 *
 * WHAT IT DOES NOT CLAIM. A turn's PREAMBLE — `init`, a `UserPromptSubmit`
 * hook, a status line — and detached work arriving between turns carry no
 * stamp and precede any reply, so no id speaks to them. The verdict for such a
 * frame is `unstated`, and the session charges it by its own slot rather than
 * by any send: that is not a reply's attribution.
 *
 * A PROMPT BATCH RUNS UNDER ITS FIRST MEMBER'S TURN. Prompts sent to join a
 * running turn that ended before folding them are still queued in the vendor,
 * and the vendor runs every queued prompt as ONE turn whose echo answers the
 * batch's LAST member (sdk.d.ts `user_message_uuids`). The session opens the
 * FIRST of them as the turn that runs and states the rest as its batch
 * ({@link SendLedger.batched}); a frame answering a member is then attributed
 * to the batch's first send while that send is named beside it, and every
 * other member the frame names is ABSORBED, as a fold is.
 *
 * A PEER SEND IS MATCHED BY ITS LIFECYCLE, NOT BY AN ECHO. An agent's prompt
 * delivered as another session's message (engine/peer-send.ts) is stamped
 * like every send, but the vendor echoes no `user_message_uuid` on the turn a
 * peer message drives. What names it is the vendor's `command_lifecycle`
 * frame, whose `command_uuid` is the uuid the shim stamped: `started` is the
 * moment the message drains into a turn. So for a send marked `peer`, and
 * only for one, that frame is a second matching path beside the echo:
 *   - between turns, `started` makes the running vendor turn that send's, and
 *     the unstamped replies that follow belong to it rather than opening a
 *     vendor-started turn;
 *   - while a vendor-started turn runs, `started` is a fold: the turn answers
 *     the peer send from there, and the vendor turn is ABSORBED, as an echo's
 *     fold is;
 *   - while another send's turn runs, `started` is the peer send folded INTO
 *     it: the peer send is ABSORBED, and the running turn goes on;
 *   - `started` for a peer send already RETIRED (one whose StartTurn was
 *     refused, which the vendor ran anyway) between turns opens a
 *     vendor-started turn, recorded at ERROR, since nothing of ours stands
 *     behind it any more;
 *   - `cancelled`, `discarded` or `refused` for an open peer send that is not
 *     the running turn's is the vendor ending it WITHOUT RUNNING IT: the send
 *     is retired and reported DROPPED, recorded at ERROR, so its turn is
 *     concluded unrun rather than left standing for a reply that will never
 *     come (cee-triage-skill, 2026-11-30: a peer send the vendor never ran
 *     stood in the send slot for 18 hours, under every prompt sent to join
 *     it).
 * `queued` and `completed` attribute nothing, and neither does a lifecycle
 * frame about any other send: an ordinary send is still matched by its echo
 * alone.
 *
 * THE VENDOR'S MAIN-THREAD COMMANDS ARE ONE QUEUE (sdk.d.ts), peer messages
 * and ordinary prompts alike, run in the order they were pushed. So a send
 * that starts between turns, by its echo or by its lifecycle, while an
 * earlier send still awaits its first reply means the vendor passed the
 * earlier one over: it is SKIPPED, recorded at ERROR and reported ABSORBED,
 * peer send or not ({@link SendLedger.skippedBy}). A send the vendor stated
 * `started` is never judged skipped: it ran, and was batched into the turn.
 *
 * A REMOTE PROMPT IS NAMED BY ITS OWN ECHO, NEVER GUESSED. A prompt typed on
 * claude.ai reaches the vendor through its Remote Control bridge, not through
 * the shim, and the vendor's replay of it (engine/replays.ts) states the uuid
 * it runs under. The session states that uuid here ({@link SendLedger.foreign})
 * before any reply to it can arrive, so a frame stamped with it is the remote
 * prompt's turn rather than an echo of a uuid nobody sent:
 *   - between turns, it opens a VENDOR-STARTED turn, which the session adopts
 *     as the remote prompt's (PROMPT_ORIGIN_REMOTE_CONTROL);
 *   - while a vendor-started turn runs, it is that turn's;
 *   - while one of the shim's sends' turns runs, the turn goes on as that
 *     send's: the remote prompt was folded into it.
 *
 * CONSTANT SIZE. The open sends are bounded by the session's own turn slots
 * (one daemon or network-resume turn, or one keep-alive) and the prompts
 * waiting to join it, enforced here as an invariant
 * ({@link OPEN_SENDS_BOUND}); the retired ring is bounded by
 * {@link RETIRED_SENDS_REMEMBERED}.
 */
import { bindLog } from "../log.js";
import type { SdkMessage } from "../sdk/types.js";
import { commandLifecycleOf, type CommandLifecycle, type CommandLifecycleState } from "./peer-send.js";
import { spawningCallOfMessage } from "../convert/fold-context.js";

const LOGGER = bindLog("shim.engine.sends", { component: "shim-engine-sends", operation: "shim.engine.sends" });

/**
 * How many sends may be open at once before the ledger refuses another.
 *
 * The session's slots allow one open send (a daemon turn, a network-resume
 * turn or a keep-alive, each waiting for the last to be answered) and the
 * prompts sent to join it, which the daemon sends all at once when it flushes
 * its held queue. The bound is the vendor's own: an echo lists at most 64
 * sends a turn consumed (sdk.d.ts `user_message_uuids`), so a send past it
 * could never be attributed. It is a throw rather than an unbounded map.
 */
export const OPEN_SENDS_BOUND = 64;

/**
 * How many answered or forgotten sends are still recognized by their echo.
 *
 * A killed turn's stop result, or a re-delivered send's late echo, can name a
 * send after the session stopped holding it open. Those are still OUR sends,
 * and recognizing them keeps them from reading as an unknown uuid.
 */
export const RETIRED_SENDS_REMEMBERED = 16;

/**
 * How many remote prompts' uuids are still recognized by their echo.
 *
 * A remote prompt's uuid is stated when its replay arrives, at its turn's
 * start, and only that turn's frames name it. Prompts typed on claude.ai come
 * one by one, a person's pace, so a handful is a wide margin.
 */
export const FOREIGN_PROMPTS_REMEMBERED = 16;

/** One send the shim pushed into the vendor, under the uuid the vendor will echo. */
export interface Send {
  /** The client uuid the send carried. */
  readonly uuid: string;
  /** The shim-side turn the send opened (a daemon turn id, a network-resume or keep-alive id). */
  readonly turnId: string;
  /** True for the shim's own keep-alive. */
  readonly keepalive: boolean;
  /**
   * True for a send delivered as another session's message: its turn is
   * matched by the vendor's `command_lifecycle`, which names it, since the
   * vendor echoes nothing for it (see the file comment).
   */
  readonly peer?: true;
}

/** The vendor turn a message belongs to, as the echoes have stated it. */
export type VendorTurn =
  /** No reply has said which turn is running: a preamble, or a frame between turns. */
  | { readonly kind: "unstated" }
  /** The turn answers this send of ours (possibly one already retired). */
  | { readonly kind: "send"; readonly send: Send; readonly retired: boolean }
  /** The vendor started this turn on its own: its first reply named no send. */
  | { readonly kind: "vendor" }
  /** The turn names only uuids the shim never sent. Attributed to nothing. */
  | { readonly kind: "unknown"; readonly uuids: readonly string[] };

/** A turn a message's echo took the running vendor turn away from. */
export type AbsorbedTurn =
  | { readonly kind: "vendor" }
  | { readonly kind: "send"; readonly send: Send };

/** What one vendor message is, relative to the shim's sends. */
export interface SendVerdict {
  /** The vendor turn this message belongs to. For a `result`, the turn it ends. */
  readonly turn: VendorTurn;
  /** This message opened a vendor-started turn. */
  readonly openedVendorTurn: boolean;
  /**
   * The turns this message's echo moved the running vendor turn away from,
   * or folded into it: each is concluded, because its own result will never
   * come.
   */
  readonly absorbed: readonly AbsorbedTurn[];
  /**
   * Sends the vendor ended WITHOUT RUNNING THEM: a peer send its
   * `command_lifecycle` stated `cancelled`, `discarded` or `refused`. Unlike
   * an absorbed send, nothing consumed it; its turn is concluded unrun.
   */
  readonly dropped: readonly Send[];
  /** True exactly when the message is a `result`: the vendor turn in {@link turn} ended. */
  readonly ended: boolean;
}

/** The lifecycle states in which the vendor ends a queued command without running it. */
const DROPPING_STATES: ReadonlySet<CommandLifecycleState> = new Set<CommandLifecycleState>(["cancelled", "discarded", "refused"]);

const UNSTATED: VendorTurn = { kind: "unstated" };

/**
 * The client uuids a vendor frame names, the one it ANSWERS first; absence when
 * it names none.
 *
 * THE SDK'S OWN ATTRIBUTION (sdk.d.ts): `user_message_uuid` is the send the
 * frame answers, stamped on its turn's first top-level assistant message, its
 * first non-ping stream event, every `thinking_tokens` frame and its `result`,
 * and moved onto a folded-in send when a fold takes the echo over.
 * `user_message_uuids` is the complete list the turn consumed; the single
 * field is always in it. An older producer states only the list's absence, so
 * a list with no single field is read as answering its LAST member, which is
 * what the SDK says the single field names.
 *
 * Read off the SDK's DECLARED fields, never an index signature, so an SDK that
 * stops declaring them is a type error here rather than an attribution that
 * silently stops working.
 */
export function stampedSends(message: SdkMessage): { readonly answers: string; readonly all: readonly string[] } | undefined {
  let stamps: { user_message_uuid?: string; user_message_uuids?: string[] } | undefined;
  if (message.type === "assistant" || message.type === "stream_event") {
    // Subagent frames are never stamped; they belong to whatever turn is running.
    if (spawningCallOfMessage(message) !== undefined) return undefined;
    stamps = message;
  } else if (message.type === "result") {
    stamps = message;
  } else if (message.type === "system" && message.subtype === "thinking_tokens") {
    stamps = message;
  }
  if (stamps === undefined) return undefined;
  const list = Array.isArray(stamps.user_message_uuids)
    ? stamps.user_message_uuids.filter((uuid) => typeof uuid === "string" && uuid !== "")
    : [];
  const single = typeof stamps.user_message_uuid === "string" && stamps.user_message_uuid !== ""
    ? stamps.user_message_uuid
    : undefined;
  const answers = single ?? list.at(-1);
  if (answers === undefined) return undefined;
  return { answers, all: list.includes(answers) ? list : [...list, answers] };
}

/** A frame that is a turn's REPLY rather than its preamble: the vendor stamps the first of these. */
export function isTopLevelReply(message: SdkMessage): boolean {
  if (message.type === "assistant") return spawningCallOfMessage(message) === undefined;
  // Every declared stream event is a reply frame: the SDK's event union has no
  // `ping` arm, which is the one kind the vendor leaves unstamped.
  if (message.type === "stream_event") return spawningCallOfMessage(message) === undefined;
  return message.type === "system" && message.subtype === "thinking_tokens";
}

/**
 * THE LEDGER: the shim's open sends, and the vendor turn now running.
 *
 * ONE CALL PER MESSAGE ({@link attribute}), in the order the vendor emits them,
 * before anything else reads the message, so every consumer sees one answer.
 */
/**
 * Told when the vendor's first top-level reply to one of the shim's prompts
 * arrives: the send, and the seconds since it was registered on the ledger's
 * monotonic clock. The shim's keep-alive sends are never reported.
 */
export type FirstReply = (send: Send, seconds: number) => void;

export class SendLedger {
  private open = new Map<string, Send>();
  /** When each prompt still awaiting its first reply was registered, monotonic ms. */
  private awaitingFirstReply = new Map<string, number>();
  /** Answered or forgotten sends, oldest first, bounded by {@link RETIRED_SENDS_REMEMBERED}. */
  private retired = new Map<string, Send>();
  /** A batch member's uuid -> the uuid of the batch's first send ({@link batched}). */
  private batchedUnder = new Map<string, string>();
  /** A consumed send's uuid -> the uuid of the send whose turn consumed it (see the file comment). */
  private consumedInto = new Map<string, string>();
  /** Remote prompts' uuids, oldest first, bounded by {@link FOREIGN_PROMPTS_REMEMBERED}. */
  private foreignPrompts = new Set<string>();
  /** Open sends the vendor's `command_lifecycle` stated `started`: it ran them, so none is ever judged skipped. */
  private startedByVendor = new Set<string>();
  private running: VendorTurn = UNSTATED;

  /**
   * `firstReply` hears each prompt's first reply (engine/measurements.ts);
   * `monoMs` is the monotonic clock it is timed on.
   */
  constructor(
    private readonly firstReply: FirstReply = () => undefined,
    private readonly monoMs: () => number = () => performance.now(),
  ) {}

  /**
   * A send is about to be pushed. Registered BEFORE the push, so the vendor
   * cannot answer a send the ledger does not yet know.
   *
   * A uuid registered twice, or more open sends than {@link OPEN_SENDS_BOUND},
   * is a defect in the caller's bookkeeping, and throws.
   */
  sent(send: Send): void {
    if (this.open.has(send.uuid)) {
      throw new Error(`send ledger: send ${send.uuid} (turn ${send.turnId}) was registered twice`);
    }
    if (this.open.size >= OPEN_SENDS_BOUND) {
      throw new Error(
        `send ledger: ${this.open.size} sends are already open; turn ${send.turnId} cannot open another ` +
          `(open: ${[...this.open.values()].map((open) => open.turnId).join(", ")})`,
      );
    }
    this.retired.delete(send.uuid);
    this.open.set(send.uuid, send);
    if (!send.keepalive) this.awaitingFirstReply.set(send.uuid, this.monoMs());
    LOGGER.debug(
      { turn_id: send.turnId, client_uuid: send.uuid, keepalive: send.keepalive, open_sends: this.open.size },
      "a send was registered under the client uuid the vendor will echo",
    );
  }

  /**
   * The session stopped holding the send's turn open for a reason other than
   * its own result — a kill, a refused push, the query's death, a teardown.
   * The send is RETIRED, not dropped: an echo that still names it (a stop
   * result) is recognized as ours.
   */
  forget(turnId: string, reason: string): void {
    for (const send of [...this.open.values()]) {
      if (send.turnId !== turnId) continue;
      this.open.delete(send.uuid);
      this.retire(send);
      LOGGER.debug(
        { turn_id: send.turnId, client_uuid: send.uuid, reason },
        "a send was retired without its answer; a late echo of it is still recognized",
      );
    }
  }

  /**
   * The open sends of `members` are queued in the vendor behind the open send
   * of `firstTurnId`, and the vendor runs them all as one prompt batch: a
   * frame answering a member is the first send's turn while the first send is
   * named beside it (see the file comment). A member re-batched under a later
   * first send is moved there.
   *
   * A turn with no open send is a defect in the caller's bookkeeping, and
   * throws.
   */
  batched(firstTurnId: string, members: readonly string[]): void {
    const first = this.openSendOf(firstTurnId);
    if (first === undefined) {
      throw new Error(`send ledger: turn ${firstTurnId} heads a prompt batch with no open send`);
    }
    for (const member of members) {
      const send = this.openSendOf(member);
      if (send === undefined) {
        throw new Error(`send ledger: turn ${member} is batched behind ${firstTurnId} with no open send`);
      }
      this.batchedUnder.set(send.uuid, first.uuid);
    }
    LOGGER.debug(
      { first_turn_id: firstTurnId, members: members.join(","), client_uuid: first.uuid },
      "prompts queued behind a send run as one prompt batch under that send's turn",
    );
  }

  /**
   * The vendor took a prompt the shim did not send (a Remote Control prompt,
   * engine/replays.ts) under `uuid`: a frame naming it is that prompt's turn,
   * never an unknown echo (see the file comment).
   */
  foreign(uuid: string): void {
    this.foreignPrompts.delete(uuid);
    this.foreignPrompts.add(uuid);
    while (this.foreignPrompts.size > FOREIGN_PROMPTS_REMEMBERED) {
      const oldest = this.foreignPrompts.keys().next();
      if (oldest.done === true) break;
      this.foreignPrompts.delete(oldest.value);
    }
    LOGGER.debug(
      { client_uuid: uuid, running: describe(this.running) },
      "the vendor took a prompt the shim did not send; a frame naming it is that prompt's turn",
    );
  }

  /** The open send of `turnId`, if the ledger holds one. */
  openSendOf(turnId: string): Send | undefined {
    for (const send of this.open.values()) if (send.turnId === turnId) return send;
    return undefined;
  }

  /** A new query is bound: it is running no vendor turn yet. Open sends stay open. */
  queryBound(): void {
    this.running = UNSTATED;
  }

  /** The vendor turn now running, for a caller between messages. */
  current(): VendorTurn {
    return this.running;
  }

  /** Attribute one vendor message. Called ONCE per message, in arrival order. */
  attribute(message: SdkMessage): SendVerdict {
    const lifecycle = commandLifecycleOf(message);
    if (lifecycle !== undefined) return this.lifecycle(lifecycle);
    const stamps = stampedSends(message);
    const absorbed: AbsorbedTurn[] = [];
    let openedVendorTurn = false;
    if (stamps !== undefined && this.namesOnlyForeign(stamps.all)) {
      openedVendorTurn = this.foreignStamped(stamps.answers);
    } else if (stamps !== undefined) {
      const next = this.stated(stamps.answers, stamps.all);
      const answered = next.kind === "send" ? next.send.uuid : undefined;
      if (next.kind === "send" && this.running.kind === "vendor") {
        // THE FOLD. A turn the vendor started on its own took one of our sends
        // in, and its echo moved onto that send: from here the turn answers it.
        absorbed.push({ kind: "vendor" });
        LOGGER.info(
          { turn_id: next.send.turnId, client_uuid: next.send.uuid },
          "a vendor-started turn folded one of the shim's sends in; the turn answers that send from here",
        );
      }
      if (
        next.kind === "send" &&
        this.running.kind === "send" &&
        this.running.send.uuid !== next.send.uuid &&
        !this.running.retired &&
        this.open.has(this.running.send.uuid)
      ) {
        absorbed.push({ kind: "send", send: this.running.send });
        LOGGER.info(
          { turn_id: next.send.turnId, absorbed_turn_id: this.running.send.turnId },
          "the vendor turn's echo moved from one of the shim's sends onto another; the first is concluded",
        );
      }
      // EVERY OTHER OPEN SEND THE TURN NAMES WAS CONSUMED BY IT (a batch the
      // vendor merged, a send folded in between tool rounds): its own turn
      // will never come, so it is concluded with this one.
      for (const uuid of stamps.all) {
        if (uuid === answered) continue;
        const consumed = this.open.get(uuid);
        if (consumed === undefined) continue;
        if (absorbed.some((turn) => turn.kind === "send" && turn.send.uuid === uuid)) continue;
        absorbed.push({ kind: "send", send: consumed });
        if (next.kind === "send") this.consumed(consumed, next.send);
      }
      if (next.kind === "send" && !next.retired && this.running.kind === "unstated") {
        for (const skipped of this.skippedBy(next.send, stamps.all)) absorbed.push({ kind: "send", send: skipped });
      }
      for (const turn of absorbed) {
        if (turn.kind !== "send") continue;
        this.open.delete(turn.send.uuid);
        this.retire(turn.send);
      }
      if (!sameTurn(next, this.running)) {
        LOGGER.debug(
          { answers: stamps.answers, all: stamps.all.join(","), attributed: describe(next) },
          "a vendor frame named the send it answers; the running vendor turn is attributed",
        );
      }
      this.running = next;
      if (next.kind === "send" && isTopLevelReply(message)) this.repliedTo(next.send);
    } else if (this.running.kind === "send" && this.running.send.peer === true && isTopLevelReply(message)) {
      // A PEER SEND'S REPLIES ARE NEVER STAMPED; its first is timed here.
      this.repliedTo(this.running.send);
    } else if (this.running.kind === "unstated" && (isTopLevelReply(message) || message.type === "result")) {
      // THE FIRST REPLY OF A TURN A STAMPED SEND STARTED IS ALWAYS STAMPED
      // (sdk.d.ts). One that names nothing opens a turn no send of ours
      // started — and so does a result with no reply ahead of it.
      this.running = { kind: "vendor" };
      openedVendorTurn = true;
      LOGGER.debug(
        { first_message: message.type, open_sends: this.open.size },
        "a vendor turn's first reply named no send; the vendor started it on its own",
      );
    }
    const turn = this.running;
    if (message.type !== "result") return { turn, openedVendorTurn, absorbed, dropped: [], ended: false };
    // A RESULT ENDS THE VENDOR TURN, whoever's it was.
    this.running = UNSTATED;
    if (turn.kind === "send" && this.open.delete(turn.send.uuid)) this.retire(turn.send);
    return { turn, openedVendorTurn, absorbed, dropped: [], ended: true };
  }

  /** Whether a frame's stamps name a remote prompt and none of the shim's sends. */
  private namesOnlyForeign(all: readonly string[]): boolean {
    return (
      all.some((uuid) => this.foreignPrompts.has(uuid)) &&
      !all.some((uuid) => this.open.has(uuid) || this.retired.has(uuid))
    );
  }

  /**
   * A frame stamped with a remote prompt's uuid alone (see the file comment).
   * Between turns it opens a vendor-started turn, and answers true; otherwise
   * the running turn goes on.
   */
  private foreignStamped(answers: string): boolean {
    switch (this.running.kind) {
      case "unstated":
      case "unknown":
        this.running = { kind: "vendor" };
        LOGGER.debug(
          { answers },
          "a vendor turn's first reply named a prompt the vendor queued itself; it opens a vendor-started turn",
        );
        return true;
      case "vendor":
        return false;
      case "send":
        LOGGER.debug(
          { answers, turn_id: this.running.send.turnId },
          "a frame of one of the shim's sends' turns named a prompt the vendor queued itself; that prompt was folded into the turn",
        );
        return false;
    }
  }

  /**
   * A `command_lifecycle` frame: the second matching path, for peer sends
   * only (see the file comment).
   */
  private lifecycle(lifecycle: CommandLifecycle): SendVerdict {
    const unchanged: SendVerdict = { turn: this.running, openedVendorTurn: false, absorbed: [], dropped: [], ended: false };
    if (DROPPING_STATES.has(lifecycle.state)) return this.droppedByVendor(lifecycle, unchanged);
    if (lifecycle.state !== "started") return unchanged;
    // A BATCH THE VENDOR DRAINED INTO ONE TURN states `started` for each of
    // its members, ordinary sends among them: none of those was passed over.
    if (this.open.has(lifecycle.commandUuid)) this.startedByVendor.add(lifecycle.commandUuid);
    const open = this.open.get(lifecycle.commandUuid);
    if (open === undefined) {
      const retired = this.retired.get(lifecycle.commandUuid);
      if (retired?.peer !== true) return unchanged;
      return this.retiredPeerStarted(retired);
    }
    if (open.peer !== true) return unchanged;
    switch (this.running.kind) {
      case "send": {
        if (this.running.send.uuid === open.uuid) return unchanged;
        // FOLDED INTO THE RUNNING TURN: the peer send is consumed by it, and
        // its own turn will never come.
        this.open.delete(open.uuid);
        this.retire(open);
        this.consumed(open, this.running.send);
        LOGGER.info(
          { turn_id: open.turnId, running_turn_id: this.running.send.turnId, client_uuid: open.uuid },
          "the vendor folded a peer send into the running turn; the peer send is concluded",
        );
        return { ...unchanged, absorbed: [{ kind: "send", send: open }] };
      }
      case "vendor": {
        this.running = { kind: "send", send: open, retired: false };
        LOGGER.info(
          { turn_id: open.turnId, client_uuid: open.uuid },
          "a vendor-started turn folded a peer send in; the turn answers that send from here",
        );
        return { turn: this.running, openedVendorTurn: false, absorbed: [{ kind: "vendor" }], dropped: [], ended: false };
      }
      case "unstated":
      case "unknown": {
        // THE ONE QUEUE: every earlier send still awaiting its first reply was
        // passed over (see the file comment).
        const skipped = this.skippedBy(open, [...this.startedByVendor]);
        for (const send of skipped) {
          this.open.delete(send.uuid);
          this.retire(send);
        }
        this.running = { kind: "send", send: open, retired: false };
        LOGGER.debug(
          { turn_id: open.turnId, client_uuid: open.uuid },
          "the vendor started a peer send's turn; the running vendor turn is attributed by its lifecycle",
        );
        return { ...unchanged, turn: this.running, absorbed: skipped.map((send) => ({ kind: "send", send })) };
      }
    }
  }

  /**
   * The vendor ended a queued command without running it (`cancelled`,
   * `discarded`, `refused`). An open peer send it names is retired and
   * reported dropped (see the file comment), unless it is the running turn's
   * own send, which its own result still ends. Any other send, or a uuid not
   * open, says nothing: an ordinary send is matched by its echo alone.
   */
  private droppedByVendor(lifecycle: CommandLifecycle, unchanged: SendVerdict): SendVerdict {
    const open = this.open.get(lifecycle.commandUuid);
    if (open?.peer !== true) return unchanged;
    if (this.running.kind === "send" && this.running.send.uuid === open.uuid) {
      LOGGER.info(
        { turn_id: open.turnId, client_uuid: open.uuid, state: lifecycle.state },
        "the vendor ended the running peer send's command; its turn's own result ends it",
      );
      return unchanged;
    }
    this.open.delete(open.uuid);
    this.retire(open);
    LOGGER.error(
      {
        turn_id: open.turnId,
        client_uuid: open.uuid,
        state: lifecycle.state,
        running: describe(this.running),
        detail: "the vendor ended a peer send it had queued without running it; its turn is concluded unrun",
      },
      "the vendor dropped a queued peer send without running it",
    );
    return { ...unchanged, dropped: [open] };
  }

  /**
   * The vendor started a peer send the shim already retired: its StartTurn
   * was refused (a hold, a lost admission), and the vendor ran it anyway.
   * Between turns it opens a turn no send of ours stands behind; while a turn
   * runs it is that turn's, which goes on.
   */
  private retiredPeerStarted(retired: Send): SendVerdict {
    LOGGER.error(
      {
        turn_id: retired.turnId,
        client_uuid: retired.uuid,
        running: describe(this.running),
        detail: "a refused peer send never reaches the agent; the vendor ran one anyway",
      },
      "the vendor started a peer send whose StartTurn was refused",
    );
    if (this.running.kind !== "unstated") {
      return { turn: this.running, openedVendorTurn: false, absorbed: [], dropped: [], ended: false };
    }
    this.running = { kind: "vendor" };
    return { turn: this.running, openedVendorTurn: true, absorbed: [], dropped: [], ended: false };
  }

  /**
   * The vendor turn an echo states, recording an unknown uuid at ERROR: the
   * single field when it is ours, else the last of ours in the list.
   */
  private stated(answers: string, all: readonly string[]): VendorTurn {
    const unknown = all.filter(
      (uuid) => !this.open.has(uuid) && !this.retired.has(uuid) && !this.foreignPrompts.has(uuid),
    );
    if (unknown.length > 0) {
      // AN INVARIANT VIOLATION, NEVER A GUESS: the vendor named a send this
      // process never registered. Nothing is attributed to any send of ours on
      // its word.
      LOGGER.error(
        {
          unknown_uuids: unknown.join(","),
          answers,
          open_sends: [...this.open.values()].map((send) => `${send.turnId}:${send.uuid}`).join(","),
          detail: "every send the shim pushes is registered before the push; an echo naming another uuid answers nothing the shim sent",
        },
        "a vendor frame echoed a client uuid the shim never sent; it is attributed to no send",
      );
    }
    const ours = all.filter((uuid) => this.open.has(uuid) || this.retired.has(uuid));
    const stated = ours.includes(answers) ? answers : ours.at(-1);
    if (stated === undefined) return { kind: "unknown", uuids: unknown };
    // A CONSUMED SEND IS THE CONSUMING SEND'S TURN, named beside it or not.
    const host = this.consumedInto.get(stated);
    // A BATCH MEMBER ANSWERED BESIDE ITS FIRST SEND IS THE FIRST SEND'S TURN.
    const first = this.batchedUnder.get(stated);
    const chosen = host ?? (first !== undefined && ours.includes(first) ? first : stated);
    const open = this.open.get(chosen);
    if (open !== undefined) return { kind: "send", send: open, retired: false };
    const retired = this.retired.get(chosen) as Send;
    return { kind: "send", send: retired, retired: true };
  }

  /**
   * The open sends the vendor SKIPPED to answer `answered`: each pushed
   * before it, never replied to, and not among the sends the answering turn
   * names. The vendor runs its queued prompts in the order they were pushed,
   * so a send older than the one a new turn answers either ran before it or
   * was consumed by it; one that did neither was dropped, and no reply will
   * ever end its turn. Each is recorded at ERROR and reported absorbed, so
   * its turn ends here, and a join waiting on it runs as its own turn (doom,
   * 2026-11-11: a re-delivered prompt the vendor dropped left the turn it
   * stood for open under every prompt sent to join it). The vendor's
   * main-thread commands are ONE queue (sdk.d.ts), so this holds for a peer
   * send as for any other: a later send starting means an earlier peer send
   * awaiting its reply was passed over too (cee-triage-skill, 2026-11-30).
   * Called on a stamped send's first echo and on a peer send's lifecycle
   * `started` between turns; `named` is the sends the vendor stated it took
   * into the turn (the echo's list, or every send stated `started`).
   */
  private skippedBy(answered: Send, named: readonly string[]): Send[] {
    const skipped: Send[] = [];
    for (const send of this.open.values()) {
      if (send.uuid === answered.uuid) break;
      if (send.keepalive || named.includes(send.uuid)) continue;
      if (!this.awaitingFirstReply.has(send.uuid)) continue;
      skipped.push(send);
    }
    for (const send of skipped) {
      LOGGER.error(
        {
          turn_id: send.turnId,
          client_uuid: send.uuid,
          answered_turn_id: answered.turnId,
          detail: "the vendor answered out of the order its prompts were pushed in",
          invariant_violation: "the vendor answers its queued prompts in the order they were pushed",
        },
        "the vendor answered a later send while an earlier one never had a reply; the earlier send was dropped and its turn is concluded",
      );
    }
    return skipped;
  }

  /**
   * `member` was consumed into `host`'s turn: a later frame naming `member` is
   * `host`'s turn (see the file comment). A send consumed into its own turn
   * records nothing.
   */
  private consumed(member: Send, host: Send): void {
    if (member.uuid === host.uuid) return;
    this.consumedInto.set(member.uuid, this.consumedInto.get(host.uuid) ?? host.uuid);
    LOGGER.debug(
      { turn_id: member.turnId, host_turn_id: host.turnId, client_uuid: member.uuid },
      "a send was consumed into another send's turn; a later frame naming it is that turn's",
    );
  }

  /** The first top-level reply to `send` arrived: it is timed, once. */
  private repliedTo(send: Send): void {
    const sentAt = this.awaitingFirstReply.get(send.uuid);
    if (sentAt === undefined) return;
    this.awaitingFirstReply.delete(send.uuid);
    this.firstReply(send, (this.monoMs() - sentAt) / 1000);
  }

  private retire(send: Send): void {
    // A send that ended without a reply is never timed.
    this.awaitingFirstReply.delete(send.uuid);
    this.startedByVendor.delete(send.uuid);
    this.retired.delete(send.uuid);
    this.retired.set(send.uuid, send);
    while (this.retired.size > RETIRED_SENDS_REMEMBERED) {
      const oldest = this.retired.keys().next();
      if (oldest.done === true) break;
      this.retired.delete(oldest.value);
      this.forgetBatch(oldest.value);
    }
  }

  /** A send no echo can name any more leaves every batch and consumption it was in. */
  private forgetBatch(uuid: string): void {
    for (const links of [this.batchedUnder, this.consumedInto]) {
      links.delete(uuid);
      for (const [member, host] of links) if (host === uuid) links.delete(member);
    }
  }

  /** The state a detaching shim hands over (engine/carry.ts). */
  carry() {
    const now = this.monoMs();
    return {
      open: this.open,
      // ELAPSED, NEVER THE INSTANT: the monotonic clock is this process's own.
      awaitingFirstReplyForMs: new Map([...this.awaitingFirstReply].map(([uuid, at]) => [uuid, now - at])),
      retired: this.retired,
      batchedUnder: this.batchedUnder,
      consumedInto: this.consumedInto,
      foreignPrompts: this.foreignPrompts,
      startedByVendor: this.startedByVendor,
      running: this.running,
    };
  }

  /** Take over the state {@link carry} answered in the shim before this one. */
  adopt(carried: ReturnType<SendLedger["carry"]>): void {
    const now = this.monoMs();
    this.awaitingFirstReply = new Map([...carried.awaitingFirstReplyForMs].map(([uuid, ms]) => [uuid, now - ms]));
    ({
      open: this.open,
      retired: this.retired,
      batchedUnder: this.batchedUnder,
      consumedInto: this.consumedInto,
      foreignPrompts: this.foreignPrompts,
      startedByVendor: this.startedByVendor,
      running: this.running,
    } = carried);
  }
}

function sameTurn(a: VendorTurn, b: VendorTurn): boolean {
  if (a.kind !== b.kind) return false;
  if (a.kind === "send" && b.kind === "send") return a.send.uuid === b.send.uuid;
  return true;
}

function describe(turn: VendorTurn): string {
  switch (turn.kind) {
    case "send":
      return `${turn.send.keepalive ? "keepalive" : "send"}:${turn.send.turnId}`;
    case "unknown":
      return "unknown";
    case "vendor":
      return "vendor";
    case "unstated":
      return "unstated";
  }
}
