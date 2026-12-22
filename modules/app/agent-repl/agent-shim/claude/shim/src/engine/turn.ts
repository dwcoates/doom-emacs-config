/**
 * engine/turn.ts — the turn: delivery, refusal, and what a kill reaches; and
 * the agent-, detached- and history-addressed verbs that hang off it.
 *
 * ONE TURN IN FLIGHT. The DAEMON is the only queue, so a second `StartTurn`
 * while one is open — or while another is still being started — is the
 * daemon's bug and is refused with `StartTurnTurnAlreadyOpen` rather than
 * queued. Queuing it here would create a second queue nobody can see, and the
 * daemon's model of what is pending would silently stop being true.
 *
 * A TURN ID IS STARTED ONCE. A `StartTurn` repeating a turn id this shim
 * already accepted is NOT a second turn: it starts nothing, delivers nothing,
 * and is answered with the success the original got, so a daemon that died
 * after this shim accepted a turn and before it recorded that acceptance
 * re-drives the submission under the same id and proceeds without the prompt
 * reaching the vendor twice. The repeat is an invariant violation, recorded at
 * ERROR. See {@link TurnEngine.repeatedStart}.
 *
 * THE ONE WAIT IS BEHIND THE SHIM'S OWN TURN (2026-09-23, widened 2026-09-28).
 * A keep-alive is this process's housekeeping, invisible outside it, and the
 * network-resume prompt is a send the shim made on its own, so a `StartTurn`
 * that lands while either holds the send slot is not refused: it WAITS for
 * that turn to leave the slot (its own result, its abandonment, or the query's
 * death) and then opens its turn exactly as it would have on an idle session.
 * The daemon sees only a `StartTurn` that took that much longer. Neither is
 * ever interrupted. A JOIN (`join_running_turn`) is never held behind a
 * shim-authored prompt (2026-11-28): that turn is the main agent's real work
 * and runs as long as the work does, so the join folds into it as into any
 * running turn, where a wait bounded for a keep-alive refused it at ERROR.
 * See {@link TurnEngine.waitOutShimTurn} for the bound and the caller's
 * abort, which are what keep the wait from losing or doubling a prompt.
 *
 * A TURN THE VENDOR STARTED ON ITS OWN IS NEVER WAITED ON, AND NEVER REFUSES
 * (ruled 2026-09-28). It is adopted beside the send slot, not into it; a
 * `StartTurn` landing during it is delivered at once, and each turn's frames
 * are matched to it by the vendor's echo of the send's client uuid
 * (engine/sends.ts), never by which one happened to be open.
 *
 * R15: THE PROMPT ROW IS WRITTEN AND ACKED FIRST. `StartTurn` writes its
 * `AgentPrompt` row and has the store's DURABLE ACK before the prompt is
 * submitted — otherwise a crash in between leaves activity hanging under a
 * prompt that was never recorded.
 *
 * HISTORY IS SERVED FROM THE STORE, NEVER FROM MEMORY. `WatchAgent` opens with
 * a page and then tails; the daemon reads older pages from the store itself
 * (storeread.v1), never through a shim. The engine keeps no
 * conversation of its own to serve from, which is why a shim bounce loses
 * nothing a consumer can see.
 */
import { create } from "@bufbuild/protobuf";
import { bindLog } from "../log.js";
import { conversationv1, shimv1 } from "../proto.js";
import { promptUpsertKey } from "../store/keys.js";
import {
  PersistenceError,
  openingOf,
  type AgentOpening,
  type AgentPageSession,
  type PersistEntry,
  type Persistence,
} from "../store/persistence.js";
import { isAgentTaskType } from "../convert/detached.js";
import {
  detachForegroundDetached,
  detachForegroundRefused,
  invalidArgument,
  killTurnKilled,
  killTurnRefused,
  notFound,
  storeUnavailable,
  emptyOpeningPage,
  startTurnAccepted,
  startTurnRefused,
  stopBashRefused,
  stopBashStopped,
  updateAgentDelivered,
  updateAgentRefused,
} from "../service/failures.js";
import type { PermissionGate } from "./permission-gate.js";
import type { LiveWorkEntry, LiveWorkTable } from "./detached.js";
import type { ForegroundUnitTable } from "./foreground.js";
import type { SessionIdentity } from "./identity.js";
import type { QueryLike } from "../sdk/types.js";
import type { TranscriptHolds } from "./rollback.js";
import { causeOfOrigin } from "./vendor-spend.js";

const LOGGER = bindLog("shim.engine.turn", { component: "shim-engine-turn", operation: "shim.engine.turn" });

/** The one turn that may be open. */
export interface OpenTurn {
  readonly id: conversationv1.TurnId;
  /** True when the shim opened this turn for its own keep-alive. */
  readonly keepalive: boolean;
  /**
   * True when no StartTurn stands behind this turn and the shim announced it
   * with a `PromptOrigin.VENDOR_STARTED` prompt row under an id it minted:
   * a turn the VENDOR started on its own, or a prompt the shim sent itself
   * (the network resume's or the vendor-error retry's). Otherwise a real turn
   * in every respect.
   */
  readonly adopted?: boolean;
  /** True when no user attends this turn: its prompt's origin is a merge remediation's. */
  readonly unattended?: boolean;
  readonly startedAtMs: number;
  /**
   * What the vendor calls answering this turn are spent under
   * (conversation.v1.VendorCallCause): its prompt origin's declared cause, or
   * the shim's own reason for a turn it opened itself.
   */
  readonly spendCause: conversationv1.VendorCallCause;
}

/**
 * The prompt origins of turns no user attends, each one a turn the whole merge
 * queue waits on: a merge's remediation of its own rebase conflicts and failing
 * tests, and a deploy's prompt hooks before and after it lands (owner ruling,
 * 2026-10-25: a hook never asks either).
 */
export const UNATTENDED_ORIGINS: ReadonlySet<conversationv1.PromptOrigin> = new Set([
  conversationv1.PromptOrigin.MERGE_CONFLICT_REPAIR,
  conversationv1.PromptOrigin.MERGE_TEST_REPAIR,
  conversationv1.PromptOrigin.MERGE_BEFORE_ACTION,
  conversationv1.PromptOrigin.MERGE_AFTER_ACTION,
]);

/** What the turn verbs need from the session that owns them. */
export interface SessionContext {
  readonly persistence: Persistence;
  readonly gate: PermissionGate;
  readonly live: LiveWorkTable;
  /** The tool calls in flight, which is what tells DetachForeground's arms apart. */
  readonly foreground: ForegroundUnitTable;
  /**
   * Tell the fold the shim is asking the vendor to move `toolUseId`'s unit at
   * the user's request, so the patch that moves it is the user's
   * (`EngineFold.noteUserDetach`).
   */
  noteUserDetach(toolUseId: string): void;
  /** Retire that request: the vendor moved nothing for it (`EngineFold.retireUserDetach`). */
  retireUserDetach(toolUseId: string, why: string): void;
  /** The session's identity, or absence before StartSession. */
  identity(): SessionIdentity | undefined;
  /** The one live query, or absence when it is dead or not yet started. */
  query(): QueryLike | undefined;
  readonly nowMs: () => number;
  /** The turn in the SEND SLOT: a daemon's, the network resume, or the keep-alive. */
  openTurn(): OpenTurn | undefined;
  /**
   * The turn the vendor started on its own and the shim adopted, beside the
   * send slot. It never refuses a StartTurn: the send is matched to its own
   * reply by the vendor's echo (engine/sends.ts), so both can run.
   */
  adoptedTurn(): OpenTurn | undefined;
  /**
   * Settles when the shim's OWN turn in the send slot — its keep-alive, or
   * the network-resume prompt — leaves it, however it leaves; absence when the
   * slot holds none.
   *
   * THE SLOT IS RELEASED SYNCHRONOUSLY with that turn's leaving, before
   * anything the leaving path awaits, so a start waiting on this runs ahead of
   * any cadence beat that could take the slot again.
   */
  shimTurnEnded(): Promise<void> | undefined;
  /** How long a `StartTurn` waits behind a keep-alive before refusing, loudly. */
  readonly keepaliveYieldBudgetMs: number;
  /**
   * Push `prompt` into the vendor's input as the send of `turn` while `into`,
   * the daemon's turn in the send slot, runs: no interrupt, and no rewind,
   * since none is owed while a real turn runs. Any number of prompts may wait
   * to join `into`, in the order they were pushed, as the vendor queues them.
   * The session writes the prompt's row once the vendor decides its fate:
   * folded into `into` at a tool boundary, or run once `into` leaves the slot
   * (the first waiting prompt as its own turn, the rest folded into it as the
   * vendor's prompt batch). The push is synchronous, so nothing can take the
   * slot between the caller's check of it and the push.
   *
   * `sentBy` (StartTurnRequest.sent_by) makes the push another session's
   * message (engine/peer-send.ts). The answer settles once the vendor queued
   * the prompt, at once for any other; it REJECTS when the vendor held it, and
   * the session has then taken the join back.
   */
  joinRunningTurn(
    prompt: conversationv1.AgentPrompt,
    turn: OpenTurn,
    into: OpenTurn,
    sentBy: shimv1.StartTurnSentBy | undefined,
  ): Promise<void>;
  /**
   * Whether an ask that is not the keep-alive's blocks the vendor: a prompt
   * sent to join the running turn is then refused (StartTurnFailure.ask_open).
   */
  askOpen(): boolean;
  /**
   * Whether the vendor's transcript already records `turnId`'s prompt, under
   * the vendor uuid the turn id derives: a StartTurn for it is then refused
   * (StartTurnFailure.prompt_recorded), since the vendor drops a repeated uuid.
   */
  promptRecorded(turnId: string): TranscriptHolds;
  /**
   * Deliver a prompt to the vendor as the send of `turn`, under a client uuid
   * the vendor echoes on its reply (engine/sends.ts).
   *
   * The session owns this because the yield obligation may have to REPLACE the
   * query (a rewind is a fresh `resume` + `resumeSessionAt`), and the query is
   * the session's.
   *
   * `sentBy` (StartTurnRequest.sent_by) delivers the prompt as another
   * session's message (engine/peer-send.ts): it settles only once the vendor
   * queued it, and REJECTS when the vendor held it instead.
   */
  submit(said: conversationv1.UserSaid, turn: OpenTurn, sentBy: shimv1.StartTurnSentBy | undefined): Promise<void>;
  /** Put `turn` in the send slot. */
  setOpenTurn(turn: OpenTurn): void;
  /**
   * Take `turn` out of whichever slot holds it — a refused push, a kill — and
   * retire its send, so a late echo of it is still recognized as ours.
   */
  releaseTurn(turn: OpenTurn): void;
  /**
   * Hold HOW the person commanded the stop about to be issued on `turn`
   * (`KillTurnRequest.commanded_by`, undefined when the caller stated none),
   * so the fold records it verbatim on that turn's interrupted terminal.
   * Noted BEFORE the interrupt, because the vendor's stop result can arrive the
   * moment the interrupt is sent.
   */
  noteStopCommand(turn: conversationv1.TurnId, command: conversationv1.AgentInterruptedByUser | undefined): void;
  /**
   * Start THE ONE BOUNDED WAIT for the vendor's result of the stop just issued
   * on `turn`, which has left its slot: if the vendor never answers within the
   * bound, the session writes the stopped turn's interrupted terminal itself
   * and lets whatever waited behind it go on (engine/session.ts
   * `armStopBound`). Nothing is armed when that result already came.
   */
  stopIssued(turn: OpenTurn): void;
  /**
   * Register an open `WatchAgent` tail so the teardown can conclude it.
   *
   * A standing tail must not be CUT at the exit: the consumer is waiting on it
   * for the interrupted terminal the teardown is about to write, and a cut
   * stream reaches it as a transport failure instead. The teardown concludes
   * every registered tail through the book's head and waits for it to end.
   *
   * Returns the callback the handler runs when its stream is finished, however
   * it finished.
   */
  watcherOpened(agent: conversationv1.AgentId, page: AgentPageSession): () => void;
  /**
   * Register one open `WatchBash` stream, so the teardown can wait for it.
   *
   * A stopped run's interrupted terminal is written by the teardown itself, and
   * a consumer must RECEIVE it before the process goes — a stream cut where a
   * terminal was owed reads as a transport failure. Returns the callback that
   * retires the registration, however the stream ended.
   */
  bashWatcherOpened(work: conversationv1.DetachedWorkId): () => void;
  /**
   * The START row this process wrote for a detached shell run, if it still
   * remembers one ({@link ShellRunStarts}): what `WatchBash` makes durable
   * before it opens, so the run's first frame is owed at once.
   */
  shellRunStart(work: conversationv1.DetachedWorkId): PersistEntry | undefined;
  /**
   * Write the `interrupted.by_user` terminal for every SHELL run in `entries`.
   *
   * THE ACT WAS OURS, SO THE RECORD IS OURS. A detached shell's rows are the
   * sidecar's, but the spool's `EXIT=` line read alone says only what code it
   * exited with — that a user asked for the stop is known here and nowhere
   * else. Subagents are untouched: their terminals come from the vendor's own
   * `task_notification`, which does state `stopped`.
   */
  concludeStoppedRuns(entries: readonly LiveWorkEntry[]): void;
  /**
   * Whether this shim has ever ANNOUNCED the named agent.
   *
   * The main agent, anything the live table holds or watched retire, and the
   * subagents the record named at reconciliation. IT IS THE PRODUCER'S SIDE OF
   * THE UNKNOWN-TARGET QUESTION, and since landing 7 it answers in two places:
   *   - The store DOES refuse a book it holds no rows for
   *     (`OpenAgentSessionFailure.unknown_agent`), and the main agent's row is
   *     created only by its first write — so this predicate is what says
   *     whether that refusal names a fresh agent whose first row is still
   *     coming (wait it out, serve an empty page) or an id nobody minted
   *     (refuse).
   *   - A store that serves an EMPTY book instead of refusing leaves the same
   *     ambiguity, and this answers it there too.
   */
  knowsAgent(agent: conversationv1.AgentId): boolean;
}

/**
 * Whether REQUEST joins the shim-authored prompt holding the send slot
 * (engine/session.ts `deliverShimPrompt`: the network resume's or the
 * vendor-error retry's). That turn is the main agent's real work, sent by the
 * shim rather than the daemon, so a join folds into it as into any running
 * turn; only a keep-alive, which is interrupted, is ever waited out by one.
 */
export function joinsShimPrompt(request: shimv1.StartTurnRequest, open: OpenTurn | undefined): boolean {
  return request.joinRunningTurn && open !== undefined && !open.keepalive && open.adopted === true;
}

/**
 * The name of the shim's own turn TURN on the records of a StartTurn waiting
 * behind it: `keepalive`, or the cause the shim opened its prompt's turn
 * under (`network_resume`, `vendor_error_retry`).
 */
export function shimTurnName(turn: OpenTurn): string {
  if (turn.keepalive) return "keepalive";
  return conversationv1.VendorCallCause[turn.spendCause].toLowerCase();
}

/** A `UserSaid` carrying one text block — how the shim spells its own prompts. */
export function textSaid(text: string): conversationv1.UserSaid {
  return create(conversationv1.UserSaidSchema, {
    content: create(conversationv1.UserContentSchema, {
      blocks: [
        create(conversationv1.UserContentBlockSchema, {
          block: { case: "text", value: create(conversationv1.TextBlockSchema, { text }) },
        }),
      ],
    }),
  });
}

/**
 * A PEER MESSAGE IS NOT A PROMPT AND IS NOT BUILT HERE. A message another
 * Claude session sent in (origin.kind "peer" — inter-session peer or subagent
 * hand-back) arrives on the vendor's stream as a user-role record, not as a
 * daemon-submitted StartTurn, so it never reaches this path. It is recognized
 * and emitted as its own peer-message row in `convert/peer.ts`
 * (convertPeerMessage), so a resumed session's peer messages draw as the
 * abbreviated purple bubble rather than a "You" prompt this function would make.
 */

/** The prompt as delivered: the daemon's id adopted, the recipient resolved. */
export function buildPrompt(
  turn: conversationv1.TurnId,
  agent: conversationv1.AgentId,
  said: conversationv1.UserSaid,
  origin: conversationv1.PromptOrigin,
): conversationv1.AgentPrompt {
  return create(conversationv1.AgentPromptSchema, { id: turn, agent, said, origin });
}

/**
 * What the vendor is sent for a prompt: what was said, then the daemon's note
 * for the agent alone (`StartTurnRequest.vendor_note`) as a closing block the
 * harness marks as its own. The prompt row keeps `said` exactly; only the
 * vendor reads the note. No note, or an empty one, sends `said` untouched.
 */
export function vendorSaid(said: conversationv1.UserSaid, note: string | undefined): conversationv1.UserSaid {
  if (note === undefined || note === "") return said;
  const blocks = [
    ...(said.content?.blocks ?? []),
    create(conversationv1.UserContentBlockSchema, {
      block: {
        case: "text",
        value: create(conversationv1.TextBlockSchema, { text: `<system-reminder>${note}</system-reminder>` }),
      },
    }),
  ];
  return create(conversationv1.UserSaidSchema, { content: create(conversationv1.UserContentSchema, { blocks }) });
}

/** The one served prompt row (R15). */
export function promptEntry(
  prompt: conversationv1.AgentPrompt,
  agentId: conversationv1.AgentId,
  keepalive: boolean,
): PersistEntry {
  const turn = prompt.id;
  if (turn === undefined) throw new Error("shim turn: a prompt with no turn id cannot be recorded");
  return {
    agentId,
    upsertKey: promptUpsertKey(turn),
    // A prompt has no vendor record yet — the shim writes it BEFORE the vendor
    // sees it, which is the whole point of R15 — so the turn id is its
    // coordinate, and it is unique by construction.
    source: { vendorUuid: turn.value, discriminator: "agent_prompt" },
    keepalive,
    // The prompt OPENS its turn, so it is that turn's first row.
    turn,
    item: { kind: "prompt", prompt },
  };
}

/**
 * How long a `KillTurn` waits for the START of the turn it names to finish.
 *
 * A LAST RESORT, NOT THE MECHANISM: the wait ends on the start's own promise,
 * and this only covers a start that never settles at all -- which would
 * already have hung the daemon's own `StartTurn` call. A forced kill exists to
 * break a wedge, so it must not become the wedge.
 *
 * MEASURED: the window between `StartTurn` reaching the engine and the turn
 * being open is two store round trips (the durable prompt row and the opening
 * page) plus the vendor submit, observed at 17ms end to end in the e2e sandbox
 * under a full `-parallel 8` run. 1s is ~60x that.
 */
const KILL_AWAITS_START_BUDGET_MS = 1_000;

/**
 * How long a `StartTurn` waits behind the shim's own keep-alive.
 *
 * A LAST RESORT, NOT THE MECHANISM: the wait ends on the keep-alive's own
 * leaving. A keep-alive normally answers "." in well under a second; through a
 * vendor 5xx storm it stays open across the vendor's own retries, each
 * `retry_after` measured at ~35-39s. Two minutes is ~3x one such retry, and
 * roughly the bound the daemon's retired re-drive held (24 attempts, ~103s).
 */
export const KEEPALIVE_YIELD_BUDGET_MS = 120_000;

/** How a wait behind the shim's own keep-alive ended. */
type KeepaliveWait = "free" | "expired" | "abandoned";

/**
 * How many accepted turn ids the shim remembers, newest last.
 *
 * CONSTANT-SIZE, per the shim's statelessness: each entry is a turn id and an
 * origin, never the prompt. The window a repeat arrives in is a daemon's death
 * and the client's retry of the one submission whose acceptance it lost; turns
 * are strictly one at a time, so only the turns the successor daemon starts
 * before that retry lands can push the original out. Sixty-four is far past any
 * such interleaving (a restored tray is a handful of holds). A repeat of an id
 * already pushed out is started as a first `StartTurn`.
 */
export const STARTED_TURNS_REMEMBERED = 64;

/** What the shim remembers of a turn it accepted. */
export interface StartedTurn {
  /** The ORIGINAL start's origin, which a repeat is answered with. */
  readonly origin: conversationv1.PromptOrigin;
}

/** The turn verbs, over one session. */
export class TurnEngine {
  constructor(private readonly session: SessionContext) {}

  /** The keep-alives a waiting StartTurn has already interrupted; see {@link interruptKeepalive}. */
  private readonly interruptedKeepalives = new WeakSet<OpenTurn>();

  /**
   * The turn whose `StartTurn` is being processed right now, and a promise
   * that settles when it is.
   *
   * A TURN WHOSE START IS IN FLIGHT IS NOT "NO TURN OPEN", and answering that
   * it is cost a whole restart. `startTurn` makes the prompt row durable and
   * reads the opening page BEFORE it calls `setOpenTurn`, so for the duration
   * of those two store round trips the session reports no open turn. Measured
   * in the e2e sandbox: `StartTurn` was called at 16:50:05.203 and answered at
   * .220; the forced restart's `KillTurn` for that same turn arrived at .213,
   * was refused `no_turn_open`, and `workspace.Restart` returned that refusal
   * to its caller -- so the relaunch never ran, the turn went on to park, and
   * `TestEmacsForcedRestartInterruptsTheTurn` sat watching a roster arm that
   * stayed `:thinking`.
   *
   * The shim is the sole owner of turn state, so the race closes here rather
   * than in each caller: a kill addressed to the turn being opened waits for
   * the open to settle and then acts on what it finds -- a killed turn if the
   * start succeeded, and the same `no_turn_open` it would have given anyway if
   * the start was refused.
   */
  private starting: { turn: string; settled: Promise<void>; behindKeepalive: boolean } | undefined;

  /**
   * The turn ids this shim accepted, oldest first, bounded by
   * {@link STARTED_TURNS_REMEMBERED}. A refused start is never recorded: it
   * started nothing, so its retry is a first start.
   */
  private started = new Map<string, StartedTurn>();

  /**
   * Whether a `StartTurn` is being processed right now.
   *
   * The keep-alive cadence reads it: a beat taken while a real start is in
   * flight would claim the turn slot the start is about to open, and the real
   * prompt would then be pushed into the keep-alive's turn.
   */
  startInFlight(): boolean {
    return this.starting !== undefined;
  }

  // -- StartTurn ------------------------------------------------------------

  async startTurn(request: shimv1.StartTurnRequest, signal?: AbortSignal): Promise<shimv1.StartTurnResponse> {
    // A REPEAT OF A TURN ID THIS SHIM ALREADY TOOK IS JUDGED FIRST, before the
    // double-submit and open-turn refusals below: those are about a DIFFERENT
    // turn, and a repeat must never wait behind a keep-alive either.
    const repeat = this.repeatedStart(request, signal);
    if (repeat !== undefined) return repeat;
    // A START WHILE ANOTHER IS BEING STARTED IS A DOUBLE-SUBMIT. The first may
    // be waiting behind a keep-alive with no turn open yet, so without this
    // refusal both would pass the open-turn check below and both be delivered.
    const already = this.starting;
    if (already !== undefined) {
      LOGGER.debug(
        { starting_turn: already.turn, requested_turn: request.turn?.value ?? "" },
        "refused a StartTurn because another StartTurn is still being started",
      );
      return startTurnRefused(
        { kind: "turnAlreadyOpen" },
        `turn ${already.turn} is still being started; the daemon holds the queue and the shim never does`,
      );
    }
    // THE MARK GOES DOWN BEFORE ANY AWAIT, so no kill can slip between the
    // call arriving and the turn being claimed. See `starting`.
    let settle = (): void => {};
    const starting = {
      turn: request.turn?.value ?? "",
      settled: new Promise<void>((resolve) => {
        settle = resolve;
      }),
      // Read NOW, synchronously: once the mark is down no beat can open a
      // keep-alive, so the answer cannot change under a kill that reads it.
      behindKeepalive: this.session.shimTurnEnded() !== undefined,
    };
    this.starting = starting;
    try {
      return await this.openTurnForStart(request, signal);
    } finally {
      if (this.starting === starting) this.starting = undefined;
      settle();
    }
  }

  /**
   * The answer to a `StartTurn` repeating a turn id this shim already took, or
   * absence for a first start.
   *
   * THE REPEAT STARTS NOTHING. It is answered with the success the original
   * got -- the prompt under the same turn id and the original's origin, and
   * the opening page THIS request asks for -- so the daemon re-driving a
   * submission whose acceptance it lost proceeds exactly as if its first call
   * had answered. A repeat racing its original, still being started, waits
   * for that start to settle: an accepted original answers the repeat as
   * above, and a refused one leaves the repeat a first start.
   *
   * Recorded at ERROR every time: the daemon starts a turn id once, and only
   * losing its own record of an acceptance brings one back.
   */
  private repeatedStart(
    request: shimv1.StartTurnRequest,
    signal: AbortSignal | undefined,
  ): Promise<shimv1.StartTurnResponse> | undefined {
    const requested = request.turn?.value ?? "";
    if (requested === "") return undefined;
    const original = this.started.get(requested);
    if (original !== undefined) {
      const state = this.session.openTurn()?.id.value === requested ? "open" : "ended";
      this.recordRepeat(request, state, original.origin);
      return this.answerRepeat(request, original);
    }
    const inFlight = this.starting;
    if (inFlight === undefined || inFlight.turn !== requested) return undefined;
    this.recordRepeat(request, "starting", undefined);
    return inFlight.settled.then(() => {
      const settled = this.started.get(requested);
      if (settled !== undefined) return this.answerRepeat(request, settled);
      LOGGER.info(
        { turn_id: requested },
        "the repeated StartTurn's original was refused; the repeat is started as a first StartTurn",
      );
      return this.startTurn(request, signal);
    });
  }

  /** Record a repeated start of `request.turn` at ERROR, with what the original is. */
  private recordRepeat(
    request: shimv1.StartTurnRequest,
    originalState: "open" | "ended" | "starting",
    originalOrigin: conversationv1.PromptOrigin | undefined,
  ): void {
    const identity = this.session.identity();
    LOGGER.error(
      {
        turn_id: request.turn?.value ?? "",
        verb: "StartTurn",
        original_state: originalState,
        original_origin: originalOrigin === undefined ? "" : conversationv1.PromptOrigin[originalOrigin],
        requested_origin: conversationv1.PromptOrigin[request.origin],
        agent_id: identity?.agentId.value ?? "",
        vendor_session_id: identity?.originalVendorSessionId ?? "",
        detail: "the daemon starts a turn id once; only a daemon that lost its record of this acceptance re-drives it",
      },
      "a StartTurn repeated a turn id this shim already started; nothing is started again and the original's success is answered",
    );
  }

  /** The success a repeat is answered with. See {@link repeatedStart}. */
  private async answerRepeat(
    request: shimv1.StartTurnRequest,
    original: StartedTurn,
  ): Promise<shimv1.StartTurnResponse> {
    const identity = this.session.identity();
    const turn = request.turn;
    const said = request.said;
    if (identity === undefined || turn === undefined || said === undefined) {
      // A turn this shim accepted had a session, and validate/ refuses a
      // request without a turn id or a prompt at the wire.
      throw new Error("shim turn: a repeated StartTurn reached the engine without a session, a turn id or a prompt");
    }
    const page = await this.openingPage(identity.agentId, openingOf(request.opening));
    return startTurnAccepted(buildPrompt(turn, identity.agentId, said, original.origin), page);
  }

  /** Remember an accepted turn id, forgetting the oldest past the bound. */
  private rememberStarted(turn: string, origin: conversationv1.PromptOrigin): void {
    this.started.set(turn, { origin });
    while (this.started.size > STARTED_TURNS_REMEMBERED) {
      const oldest = this.started.keys().next();
      if (oldest.done === true) break;
      this.started.delete(oldest.value);
    }
  }

  /** `startTurn`'s body; the mark around it is what makes a kill wait. */
  private async openTurnForStart(
    request: shimv1.StartTurnRequest,
    signal: AbortSignal | undefined,
  ): Promise<shimv1.StartTurnResponse> {
    const requested = request.turn?.value ?? "";
    // FIRST, BEFORE ANY OTHER CHECK: the shim's own turn in the slot is
    // waited out, and everything below then judges the session as that turn
    // left it (a query that died under it answers `query_dead`, exactly as it
    // would have with no such turn in the story). A JOIN IS NEVER HELD BEHIND
    // A SHIM-AUTHORED PROMPT: that turn is the main agent's real work, which
    // runs as long as the work does, so the join folds into it like into any
    // running turn rather than waiting out a bound sized for a keep-alive.
    const waited = joinsShimPrompt(request, this.session.openTurn()) ? "free" : await this.waitOutShimTurn(requested, signal);
    if (waited === "expired") {
      return startTurnRefused(
        { kind: "vendorRefused" },
        `the session did not become free to take turn ${requested} within ${this.session.keepaliveYieldBudgetMs}ms`,
      );
    }
    if (waited === "abandoned") {
      return startTurnRefused(
        { kind: "vendorRefused" },
        `the caller abandoned turn ${requested} before the session was free to take it; nothing was delivered`,
      );
    }
    const identity = this.session.identity();
    if (identity === undefined) {
      return startTurnRefused({ kind: "noSession" }, "no session has been started on this shim");
    }
    // A PROMPT THE VENDOR ALREADY RECORDED IS NEVER PUSHED AGAIN, as a start or
    // a join. It goes under the vendor uuid its turn id derives
    // (convert/ids.ts promptVendorUuid), and the vendor silently drops a
    // message whose uuid its transcript holds: pushed, it opens a turn the
    // vendor never runs and no reply ever ends. A repeat of a turn THIS shim
    // took was answered above (repeatedStart), so a recorded prompt here was
    // delivered by an earlier process, and its turn already ran.
    const recorded = this.session.promptRecorded(requested);
    if (recorded.kind === "unreadable") {
      return startTurnRefused(
        { kind: "vendorRefused" },
        `the vendor transcript could not be read to tell whether turn ${requested}'s prompt is already recorded: ${recorded.detail}`,
      );
    }
    if (recorded.kind === "recorded") {
      LOGGER.error(
        {
          turn_id: requested,
          join_running_turn: request.joinRunningTurn,
          detail: "a prompt is delivered once; the daemon retires an entry it delivered, so a recorded prompt asked for again means its delivery was lost from the daemon's records",
        },
        "refused a StartTurn whose prompt the vendor already recorded; nothing was pushed",
      );
      return startTurnRefused(
        { kind: "promptRecorded" },
        `the vendor transcript already records turn ${requested}'s prompt; pushed again, the vendor would drop it and the turn would never end`,
      );
    }
    const open = this.session.openTurn();
    if (open !== undefined && request.joinRunningTurn && !open.keepalive) {
      return this.joinRunningTurn(request, identity.agentId, open);
    }
    if (open !== undefined) {
      LOGGER.debug(
        { open_turn: open.id.value, requested_turn: requested },
        "refused a second StartTurn because one turn is already in flight",
      );
      return startTurnRefused(
        { kind: "turnAlreadyOpen" },
        `turn ${open.id.value} is already in flight; the daemon holds the queue and the shim never does`,
      );
    }
    // A JOIN WITH NO TURN TO JOIN IS REFUSED, never run as a plain start. The
    // daemon sends a join only while it holds a turn in flight, so none open
    // here means that turn's terminal is on its way to it (a stopped turn the
    // shim concluded, engine/session.ts). Started, the prompt would run and end
    // while the daemon still held the turn it joined in flight, with nothing
    // left to end that turn (container-sidebar-overhaul, 2026-12-14). Refused,
    // the daemon holds it for that turn's end and delivers it as the next turn.
    // A turn the vendor started runs beside a start, as ever.
    if (request.joinRunningTurn && this.session.adoptedTurn() === undefined) {
      LOGGER.info(
        { turn_id: requested, open_turn: "none" },
        "refused a StartTurn sent to join the running turn: no turn is open to join; the daemon holds it for that turn's end",
      );
      return startTurnRefused(
        { kind: "noTurnToJoin" },
        `turn ${requested} was sent to join the running turn, but no turn is open to join; it is never run as a plain start`,
      );
    }
    if (this.session.query() === undefined) {
      return startTurnRefused({ kind: "queryDead" }, "the vendor query is dead; nothing can accept a prompt");
    }
    const turn = request.turn;
    const said = request.said;
    if (turn === undefined || said === undefined) {
      // validate/ refuses this at the wire; the guard keeps the invariant local.
      throw new Error("shim turn: StartTurn reached the engine without a turn id or a prompt");
    }
    const prompt = buildPrompt(turn, identity.agentId, said, request.origin);
    const promptRow = promptEntry(prompt, identity.agentId, false);
    // R15: the prompt row is DURABLE before anything the turn does is written.
    try {
      await this.session.persistence.writeDurable([promptRow]);
    } catch (err) {
      if (!(err instanceof PersistenceError)) throw err;
      // A STORE OUTAGE IS NOT A REFUSED TURN. The daemon asked for work the
      // vendor can do, and answering Code.Internal would leave it unable to
      // tell an unreachable store from a shim defect; refusing the turn would
      // make the record plane's availability the session's. The row is ALREADY
      // HELD on the ordered retry buffer, which owns the outage: it replays,
      // keeps its degraded window and store_unreachable fault standing, and
      // never drops it. Re-queuing it here would write it twice.
      if (err.kind === "invalid_request") {
        // The store read the row and cannot carry it; the writer has already
        // named it at ERROR and raised a converter_defect fault. The turn
        // still runs -- the vendor can do the work -- with the refusal stated.
        LOGGER.error(
          { turn_id: turn.value, upsert_key: promptRow.upsertKey, kind: err.kind, cause: err.message },
          "the store refused the prompt row as malformed; the turn runs without it",
        );
      } else {
        LOGGER.error(
          { turn_id: turn.value, upsert_key: promptRow.upsertKey, kind: err.kind, cause: err.message },
          "the prompt row could not be acked before the turn; the retry buffer holds it in order",
        );
      }
    }
    // ONE CALL SUBMITS AND PAINTS — and the page is read BEFORE the prompt is
    // delivered, not after. R15 (RULED) says a fresh session's opening page
    // holds EXACTLY the prompt row, and the prompt row is already durable here,
    // so reading now is what makes that deterministic. Reading after the submit
    // instead made the page's contents a RACE against however fast the vendor
    // answered: a turn whose first API response opened a reasoning block before
    // the read returned painted two entries, and one whose vendor was a
    // millisecond slower painted one. A consumer's first paint still carries
    // the turn it just opened, and everything the turn goes on to produce
    // reaches it on its own WatchAgent.
    const page = await this.openingPage(identity.agentId, openingOf(request.opening));
    // THE SLOT IS JUDGED AGAIN AFTER THE AWAITS. The vendor can start a turn of
    // its own while this start writes its prompt row and reads its page, and
    // the shim adopts that turn into the slot (engine/session.ts). Opening this
    // turn over it would deliver the prompt into a running turn and rename that
    // turn's rows mid-flight, so the start is refused exactly as if the adopted
    // turn had been open when it arrived; nothing was delivered.
    //
    // A TURN THE VENDOR STARTS ON ITS OWN MEANWHILE DOES NOT TAKE THIS SLOT: it
    // is adopted beside it (engine/session.ts), and this prompt is delivered
    // anyway, matched to its own reply by the vendor's echo of its client uuid
    // (engine/sends.ts, ruled 2026-09-28). So nothing may have taken the send
    // slot during the awaits: the start mark keeps the keep-alive beat and the
    // network resume out. One found there anyway is an invariant break, and
    // the start is refused undelivered rather than pushed into it.
    const taken = this.session.openTurn();
    if (taken !== undefined) {
      LOGGER.error(
        {
          open_turn: taken.id.value,
          requested_turn: requested,
          detail: "the start mark keeps every other writer of the send slot out while a StartTurn is being started",
        },
        "the send slot was taken while a StartTurn was being started; refusing the turn undelivered",
      );
      return startTurnRefused(
        { kind: "turnAlreadyOpen" },
        `turn ${taken.id.value} took the send slot while turn ${requested} was being started; nothing was delivered`,
      );
    }
    const opened: OpenTurn = {
      id: turn,
      keepalive: false,
      unattended: UNATTENDED_ORIGINS.has(request.origin),
      startedAtMs: this.session.nowMs(),
      spendCause: causeOfOrigin(request.origin),
    };
    this.session.setOpenTurn(opened);
    try {
      await this.session.submit(vendorSaid(said, request.vendorNote), opened, request.sentBy);
    } catch (err) {
      this.session.releaseTurn(opened);
      const detail = err instanceof Error ? err.message : String(err);
      LOGGER.error({ turn_id: turn.value, cause: detail }, "the vendor refused the prompt");
      return startTurnRefused({ kind: "vendorRefused" }, detail);
    }
    this.rememberStarted(turn.value, request.origin);
    LOGGER.info(
      { turn_id: turn.value, origin: request.origin, page_entries: page.entries.length },
      "opened a turn, delivered its prompt, and painted the opening page",
    );
    return startTurnAccepted(prompt, page);
  }

  /**
   * `join_running_turn` with a real turn running (the daemon's, or a
   * shim-authored prompt's, {@link joinsShimPrompt}): the prompt is
   * pushed into the vendor's input at once, and the session writes its row
   * when the vendor decides its fate (see the SessionContext's
   * `joinRunningTurn`).
   *
   * THE PUSH PRECEDES EVERY AWAIT. The running turn can end at any moment,
   * and the session promotes a waiting join the instant it does; checked and
   * pushed in one synchronous step, the join is either registered before the
   * turn leaves the slot or never made.
   */
  private async joinRunningTurn(
    request: shimv1.StartTurnRequest,
    agentId: conversationv1.AgentId,
    running: OpenTurn,
  ): Promise<shimv1.StartTurnResponse> {
    if (this.session.query() === undefined) {
      return startTurnRefused({ kind: "queryDead" }, "the vendor query is dead; nothing can accept a prompt");
    }
    const turn = request.turn;
    const said = request.said;
    if (turn === undefined || said === undefined) {
      // validate/ refuses this at the wire; the guard keeps the invariant local.
      throw new Error("shim turn: StartTurn reached the engine without a turn id or a prompt");
    }
    // AN OPEN ASK REFUSES THE JOIN, checked in the same synchronous step as
    // the push: the vendor would take the prompt in only once the user
    // answered, so it is never pushed and the daemon keeps it held. An ask
    // that opens after the push takes the join back instead
    // (conversation.v1.SessionJoinWithdrawn).
    if (this.session.askOpen()) {
      LOGGER.info(
        { turn_id: turn.value, running_turn: running.id.value },
        "an ask blocks the vendor, so the prompt sent to join the running turn is refused; the daemon keeps it held",
      );
      return startTurnRefused(
        { kind: "askOpen" },
        "an ask blocks the vendor; the prompt could join the running turn only once the ask is answered",
      );
    }
    const prompt = buildPrompt(turn, agentId, said, request.origin);
    const joining: OpenTurn = { id: turn, keepalive: false, startedAtMs: this.session.nowMs(), spendCause: causeOfOrigin(request.origin) };
    let admitted: Promise<void>;
    try {
      admitted = this.session.joinRunningTurn(prompt, joining, running, request.sentBy);
    } catch (err) {
      const detail = err instanceof Error ? err.message : String(err);
      LOGGER.error(
        { turn_id: turn.value, running_turn: running.id.value, cause: detail },
        "the vendor refused the prompt sent to join the running turn",
      );
      return startTurnRefused({ kind: "vendorRefused" }, detail);
    }
    // AN AGENT'S PROMPT IS ACCEPTED ONCE THE VENDOR QUEUED IT: one it held
    // instead is refused, and the session has taken the join back.
    try {
      await admitted;
    } catch (err) {
      const detail = err instanceof Error ? err.message : String(err);
      LOGGER.error(
        { turn_id: turn.value, running_turn: running.id.value, cause: detail },
        "the vendor did not queue the prompt sent to join the running turn",
      );
      return startTurnRefused({ kind: "vendorRefused" }, detail);
    }
    this.rememberStarted(turn.value, request.origin);
    const page = await this.openingPage(agentId, openingOf(request.opening));
    LOGGER.info(
      { turn_id: turn.value, running_turn: running.id.value, origin: request.origin },
      "sent a prompt to join the running turn after its current tool call; nothing was interrupted",
    );
    return startTurnAccepted(prompt, page);
  }

  /**
   * Wait for the shim's own turn — its keep-alive, or the network-resume
   * prompt — to leave the send slot, when one holds it. A keep-alive is
   * interrupted first ({@link interruptKeepalive}) so it leaves at once; the
   * network-resume prompt is a real delivery and is waited out.
   *
   * NO PROMPT IS LOST OR DOUBLED BY THE WAIT. Nothing of the turn exists until
   * the wait is over — no prompt row, no open turn, no send — so every way out
   * of it that is not "free" leaves nothing behind:
   *   - `expired`: the bound ran out with that turn still open. Refused
   *     LOUDLY (ERROR): a shim turn the vendor never answers is a wedged
   *     session, and the daemon surfaces the refusal as the turn's failure.
   *   - `abandoned`: the caller's signal aborted — the daemon gave up on the
   *     call — so the turn is never delivered behind its back. INFO: the
   *     caller left; nothing is wrong with the session.
   */
  private async waitOutShimTurn(turn: string, signal: AbortSignal | undefined): Promise<KeepaliveWait> {
    const ended = this.session.shimTurnEnded();
    if (ended === undefined) return "free";
    const budgetMs = this.session.keepaliveYieldBudgetMs;
    const holder = this.session.openTurn();
    if (holder === undefined) {
      // shimTurnEnded answers a promise only while the slot holds a shim turn.
      throw new Error(`shim turn: StartTurn ${turn} waits behind a shim turn, but the send slot holds none`);
    }
    const behind = shimTurnName(holder);
    LOGGER.info(
      { turn_id: turn, budget_ms: budgetMs, shim_turn: behind },
      "a StartTurn arrived while the shim's own turn runs; it waits for that turn to end, then opens its turn",
    );
    if (holder?.keepalive) await this.interruptKeepalive(holder, turn);
    let timer: ReturnType<typeof setTimeout> | undefined;
    let onAbort: (() => void) | undefined;
    const expired = new Promise<KeepaliveWait>((resolve) => {
      timer = setTimeout(() => resolve("expired"), budgetMs);
    });
    const abandoned = new Promise<KeepaliveWait>((resolve) => {
      if (signal === undefined) return;
      if (signal.aborted) {
        resolve("abandoned");
        return;
      }
      onAbort = () => resolve("abandoned");
      signal.addEventListener("abort", onAbort, { once: true });
    });
    try {
      const outcome = await Promise.race([ended.then((): KeepaliveWait => "free"), expired, abandoned]);
      if (outcome === "expired") {
        LOGGER.error(
          { turn_id: turn, budget_ms: budgetMs, shim_turn: behind, detail: "the shim's own turn never left the send slot" },
          "a StartTurn waited out its budget behind the shim's own turn; refusing the turn undelivered",
        );
      } else if (outcome === "abandoned") {
        LOGGER.info(
          { turn_id: turn },
          "the caller abandoned a StartTurn while it waited behind the shim's own turn; nothing was delivered",
        );
      } else {
        LOGGER.debug({ turn_id: turn }, "the shim's own turn left the send slot; the waiting StartTurn opens its turn");
      }
      return outcome;
    } finally {
      if (timer !== undefined) clearTimeout(timer);
      if (onAbort !== undefined) signal?.removeEventListener("abort", onAbort);
    }
  }

  /**
   * End the keep-alive a real prompt is waiting behind, NOW.
   *
   * A KEEP-ALIVE IS WORTH NOTHING TO A WAITING PROMPT. The prompt rolls the
   * vendor context back past every keep-alive before it is delivered
   * (engine/keepalive.ts, the yield obligation), so whatever the keep-alive
   * would have produced is discarded anyway. Letting it run on only makes the
   * user wait on a turn nobody asked for, and a keep-alive whose API call hangs
   * (an outage) would hold every prompt behind it for the whole yield budget.
   *
   * THE SLOT IS NOT RELEASED HERE. The interrupt makes the vendor end the
   * keep-alive with its own result, which closes the turn through the one slot
   * writer and settles the wait the caller holds. Releasing the slot early
   * would let that late result be attributed to the prompt's turn.
   *
   * ONCE PER KEEP-ALIVE: a second waiting StartTurn finds it already
   * interrupted and only waits.
   */
  private async interruptKeepalive(keepalive: OpenTurn, turn: string): Promise<void> {
    if (this.interruptedKeepalives.has(keepalive)) return;
    this.interruptedKeepalives.add(keepalive);
    const query = this.session.query();
    if (query === undefined) {
      LOGGER.info(
        { turn_id: turn, keepalive_turn: keepalive.id.value },
        "no vendor query to interrupt under the keep-alive; the StartTurn waits for the slot as before",
      );
      return;
    }
    try {
      await query.interrupt();
      LOGGER.info(
        { turn_id: turn, keepalive_turn: keepalive.id.value },
        "interrupted the keep-alive a real prompt was waiting behind; the prompt opens its turn when the keep-alive's result closes it",
      );
    } catch (err) {
      LOGGER.error(
        {
          turn_id: turn,
          keepalive_turn: keepalive.id.value,
          cause: err instanceof Error ? err.message : String(err),
        },
        "the vendor refused the interrupt of the keep-alive a real prompt waits behind; the prompt waits out the keep-alive within its budget",
      );
    }
  }

  /**
   * The opening page StartTurn answers with.
   *
   * The page session's tail is closed IMMEDIATELY: StartTurn paints once and the
   * consumer follows with its own WatchAgent, so a tail left open here would be
   * a second reader of the same book that nobody drains.
   *
   * A store that cannot be read does NOT fail the call: the prompt is already
   * durable and already delivered, so a failure would tell the daemon a turn did
   * not start that is running. The empty page says "nothing to paint from here".
   */
  private async openingPage(
    agent: conversationv1.AgentId,
    opening: AgentOpening,
  ): Promise<conversationv1.HistoryPage> {
    try {
      // READ, NOT WATCH: the one-shot verb, so the store mints no watch token
      // for a tail this call never stands. There is no session to close, which
      // is the point — an abandoned token is one the store can never reclaim.
      return await this.session.persistence.readFirstPage(agent, opening);
    } catch (err) {
      const detail = err instanceof Error ? err.message : String(err);
      LOGGER.debug(
        { agent_id: agent.value, cause: detail },
        "the opening page could not be read; answering an empty page rather than failing a turn that is running",
      );
      return emptyOpeningPage();
    }
  }

  // -- UpdateAgent ----------------------------------------------------------

  async updateAgent(request: shimv1.UpdateAgentRequest): Promise<shimv1.UpdateAgentResponse> {
    const identity = this.session.identity();
    if (identity === undefined) {
      return updateAgentRefused({ kind: "noSession" }, "no session has been started on this shim");
    }
    const input = request.input;
    if (input === undefined) {
      throw new Error("shim turn: UpdateAgent reached the engine with no input");
    }
    const target = request.target ?? identity.agentId;
    const isMain = target.value === identity.agentId.value;
    switch (input.input.case) {
      case "stop":
        return this.stopAgent(target, isMain);
      case "answer":
        return this.answer(input.input.value, target, isMain);
      case "prompt":
        return this.promptAgent(target, isMain);
      default:
        throw new Error("shim turn: UpdateAgent reached the engine with no input arm");
    }
  }

  /**
   * The live entry a non-main `AgentId` addresses, or `undefined`.
   *
   * ONE HANDLE, NO VENDOR IDS. A subagent's `AgentId` on the wire is the
   * SPAWNING CALL's tool_use_id -- the vendor's own task id never crosses the
   * boundary -- so a target resolves through the spawn map as well as by the
   * task id. Resolving only the task id refuses every address a consumer was
   * actually given.
   */
  private liveTarget(target: conversationv1.AgentId): LiveWorkEntry | undefined {
    return (
      this.session.live.all().find((item) => item.taskId === target.value) ??
      this.session.live.byToolUseId(target.value)
    );
  }

  private async stopAgent(
    target: conversationv1.AgentId,
    isMain: boolean,
  ): Promise<shimv1.UpdateAgentResponse> {
    const query = this.session.query();
    if (query === undefined) {
      return updateAgentRefused({ kind: "nothingRunning" }, "the vendor query is dead; nothing is running");
    }
    if (isMain) {
      if (this.servedTurn() === undefined) {
        return updateAgentRefused({ kind: "nothingRunning" }, "the main agent has no turn in flight");
      }
      // Callback liveness FIRST: an unresolved canUseTool promise survives an
      // interrupt and wedges the vendor.
      this.session.gate.standDown("the main agent was stopped", "denied");
      await query.interrupt();
      LOGGER.debug({ agent_id: target.value }, "interrupted the main agent");
      return updateAgentDelivered();
    }
    // ONE HANDLE, NO VENDOR IDS. A subagent's `AgentId` on the wire is the
    // SPAWNING CALL's tool_use_id — the vendor's own task id never crosses the
    // boundary — so a target is resolved through the spawn map as well as by
    // the task id. Looking only at the task id refused every stop a consumer
    // addressed by the id it was actually given.
    const entry = this.liveTarget(target);
    if (entry === undefined) {
      return updateAgentRefused(
        { kind: "unknownAgent" },
        `no live work is addressed by ${JSON.stringify(target.value)}`,
      );
    }
    await query.stopTask(entry.taskId);
    LOGGER.info({ agent_id: target.value, task_id: entry.taskId }, "stopped a subagent by its task id");
    return updateAgentDelivered();
  }

  /**
   * Deliver a consumer's answer to the agent that asked.
   *
   * THE ADDRESSEE IS RESOLVED BEFORE THE GATE IS ASKED. The gate holds one
   * book for the whole session, so an ask raised under a subagent stays in it
   * after that subagent is stopped: answering it would settle a promise for an
   * agent that is gone and report `delivered` for a delivery that reached
   * nobody. A non-main target the live table no longer holds is therefore
   * refused `unknown_agent` -- the same arm a stop addressed to it answers --
   * which the daemon relays BY NAME (daemon/ERROR-ARMS.md, "Interrupt /
   * AnswerPermission / AnswerQuestion").
   */
  private answer(
    answer: conversationv1.AgentAnswer,
    target: conversationv1.AgentId,
    isMain: boolean,
  ): Promise<shimv1.UpdateAgentResponse> {
    if (!isMain && this.liveTarget(target) === undefined) {
      return Promise.resolve(
        updateAgentRefused(
          { kind: "unknownAgent" },
          `no live work is addressed by ${JSON.stringify(target.value)}, so its ask can no longer be answered`,
        ),
      );
    }
    switch (answer.answer.case) {
      case "questionAnswer": {
        const value = answer.answer.value;
        const ask = value.ask;
        const answers = value.answers;
        if (ask === undefined || answers === undefined) {
          throw new Error("shim turn: a question answer carries no ask or no answers");
        }
        const outcome = this.session.gate.answerQuestion(ask, answers);
        return Promise.resolve(this.answerOutcome(outcome, "question", ask.value));
      }
      case "permissionDecision": {
        const outcome = this.session.gate.decidePermission(answer.answer.value);
        return Promise.resolve(
          this.answerOutcome(outcome, "permission", answer.answer.value.ask?.value ?? ""),
        );
      }
      default:
        throw new Error("shim turn: an answer carries no arm");
    }
  }

  private answerOutcome(
    outcome: "delivered" | "no_open_ask" | "answer_mismatch",
    what: string,
    id: string,
  ): shimv1.UpdateAgentResponse {
    if (outcome === "delivered") return updateAgentDelivered();
    if (outcome === "no_open_ask") {
      return updateAgentRefused({ kind: "noOpenAsk" }, `no ${what} is open under ${JSON.stringify(id)}`);
    }
    return updateAgentRefused(
      { kind: "answerMismatch" },
      `the answer echoed for ${JSON.stringify(id)} does not match the ${what} the shim is holding`,
    );
  }

  /**
   * Prompt an EXISTING agent.
   *
   * REFUSED, AND THE GAP IS REPORTED RATHER THAN IMPROVISED. The pinned SDK
   * declares no route that delivers a prompt to a named subagent: `streamInput`
   * takes an `SDKUserMessage` whose `parent_tool_use_id` is documented as which
   * tool use a message BELONGS TO (the tool-result path) and whose
   * `subagent_type`/`task_description` are documented as which subagent
   * PRODUCED a message — neither is an address. Guessing that one of them
   * doubles as a delivery address would, if wrong, inject the user's words into
   * the main thread as if the user had said them there.
   *
   * The main agent is refused separately and for a different reason: prompting
   * it is `StartTurn`, and accepting it here would create a second submitter.
   */
  private promptAgent(
    target: conversationv1.AgentId,
    isMain: boolean,
  ): Promise<shimv1.UpdateAgentResponse> {
    if (isMain) {
      return Promise.resolve(
        updateAgentRefused(
          { kind: "unknownAgent" },
          "UpdateAgent.prompt never targets the session's own turn; StartTurn is that verb",
        ),
      );
    }
    // THE ADDRESSEE'S STATE IS ANSWERED FIRST. A subagent whose own turn is
    // still running is BUSY, and the route question never arises: the daemon
    // relays this as SubmitPromptError.bubble_refused{agent_busy}, and this
    // refusal is that relay's one producer (landing 7). The live table holds
    // only running work -- an entry retires the moment its task settles -- so
    // an entry addressed by the target IS the running turn.
    //
    // `local_agent` (or an unstated kind, which the vendor leaves unset for a
    // spawned agent) is the AGENT kind; a `local_bash` shell under the same
    // handle is not an agent and is left to the route refusal below.
    const busy = this.session.live
      .all()
      .find((item) => item.taskId === target.value || item.toolUseId === target.value);
    if (
      busy !== undefined &&
      isAgentTaskType(busy.taskType)
    ) {
      LOGGER.debug(
        { agent_id: target.value, task_id: busy.taskId },
        "refused UpdateAgent.prompt because the subagent's own turn is already running",
      );
      return Promise.resolve(
        updateAgentRefused(
          { kind: "agentBusy" },
          `agent ${JSON.stringify(target.value)} has a turn of its own already running; ` +
            "a prompt to a busy subagent is refused rather than queued",
        ),
      );
    }
    LOGGER.debug(
      { agent_id: target.value, gap: "no_declared_subagent_prompt_route" },
      "refused UpdateAgent.prompt because the pinned SDK declares no route to a named agent",
    );
    // NOT `nothingRunning`: that is a claim about the AGENT'S STATE, and it
    // would send a caller looking for a live agent that was live all along. The
    // gap is the SDK's — no route reaches a named agent — and the same input to
    // the main agent would deliver.
    return Promise.resolve(
      updateAgentRefused(
        { kind: "notDeliverable" },
        `the pinned agent SDK declares no route that delivers a prompt to agent ${JSON.stringify(target.value)}; ` +
          "the shim refuses rather than guessing an address (reported as a contract gap)",
      ),
    );
  }

  // -- KillTurn -------------------------------------------------------------

  async killTurn(request: shimv1.KillTurnRequest): Promise<shimv1.KillTurnResponse> {
    if (this.session.identity() === undefined) {
      return killTurnRefused({ kind: "noSession" }, "no session has been started on this shim");
    }
    const requested = request.turn?.value ?? "";
    await this.awaitStartOf(requested);
    const open = this.servedTurn(requested);
    // AN INTERRUPT ENDS ONLY THE SYNCHRONOUS TURN. Detached work — background
    // subagents, shells, monitors, workflows — outlives the turn that spawned
    // it by design, and it ends only through its own per-task stop or a
    // FORCED kill. So a non-forced kill of a turn that already closed has
    // nothing to end, whatever that turn left running; a forced one still ends
    // what it spawned.
    //
    // REGRESSION (2026-09-23): a non-forced kill used to REFUSE `live` whenever
    // the turn had spawned live work, so an interjection could never interrupt
    // such a turn. It now interrupts the turn and leaves the work live.
    if (open === undefined) {
      const orphaned = this.session.live.spawnedBy(requested);
      if (orphaned.length === 0 || !request.force) {
        LOGGER.debug(
          { turn_id: requested, force: request.force, live: orphaned.length },
          "refused KillTurn because no turn is open; any live work the turn left keeps running",
        );
        return killTurnRefused({ kind: "noTurnOpen" }, "no turn is open");
      }
      return this.killSpawnedWork(requested, orphaned);
    }
    if (requested !== open.id.value) {
      return killTurnRefused(
        { kind: "notTheOpenTurn" },
        `turn ${JSON.stringify(requested)} is not the open turn (${open.id.value})`,
      );
    }
    const spawned = request.force ? this.session.live.spawnedBy(open.id.value) : [];
    await this.interrupt(open, spawned, request.commandedBy);
    const killed = create(conversationv1.TurnKilledSchema, {
      how:
        spawned.length === 0
          ? { case: "agentOnly", value: create(conversationv1.TurnKilledAgentOnlySchema, {}) }
          : {
              case: "forced",
              value: create(conversationv1.TurnKilledForcedSchema, {
                stoppedWork: this.session.live.workIds(spawned),
              }),
            },
    });
    if (request.force) {
      LOGGER.info({ turn_id: open.id.value, stopped: spawned.length }, "killed a turn and everything it spawned");
    } else {
      LOGGER.info(
        { turn_id: open.id.value, spared: this.session.live.spawnedBy(open.id.value).length },
        "interrupted a turn; the detached work it spawned keeps running",
      );
    }
    return killTurnKilled(killed);
  }

  /**
   * Interrupt `open` and stop `spawned`: THE ONE STOP of an open turn, shared by
   * KillTurn (forced or not) and RollBackSession, so a rollback interrupts a
   * turn exactly as an unforced kill does and the daemon sees the same
   * interrupted terminal on WatchAgent. Every such stop then waits a bounded
   * time for the vendor's stop result ({@link SessionContext.stopIssued}).
   */
  private async interrupt(
    open: OpenTurn,
    spawned: readonly LiveWorkEntry[],
    commandedBy: conversationv1.AgentInterruptedByUser | undefined,
  ): Promise<void> {
    const query = this.session.query();
    // Callback liveness before the interrupt, always.
    this.session.gate.standDown(`turn ${open.id.value} was killed`, "denied");
    this.session.noteStopCommand(open.id, commandedBy);
    if (query !== undefined) {
      // The session declares the per-task stop (`perTaskStopAffordance`), so
      // the vendor's interrupt ends the turn and spares its background work.
      await query.interrupt();
    }
    await this.stopWork(spawned);
    this.session.releaseTurn(open);
    this.session.stopIssued(open);
  }

  /**
   * Stop each item of detached work through the vendor's per-task stop, and
   * conclude it. Shared by every forced kill and by RollBackSession.
   */
  private async stopWork(spawned: readonly LiveWorkEntry[]): Promise<void> {
    const query = this.session.query();
    if (query !== undefined) {
      for (const entry of spawned) await query.stopTask(entry.taskId);
    }
    // A SUBAGENT'S TERMINAL ARRIVES ON ITS OWN, in the `task_notification` the
    // stop provokes; A SHELL'S DOES NOT, because no vendor message states that
    // a shell run was stopped. Every item a stop named concludes, or the
    // consumer is left watching work that will never end.
    this.session.concludeStoppedRuns(spawned);
  }

  // -- RollBackSession ------------------------------------------------------

  /**
   * RollBackSession's interrupt: the turn a consumer may address, interrupted
   * exactly as an unforced KillTurn interrupts it — its detached work spared.
   * Answers the turn it interrupted, or absence when none was open.
   */
  async interruptForRollback(): Promise<OpenTurn | undefined> {
    const open = this.servedTurn();
    if (open === undefined) return undefined;
    await this.interrupt(open, [], undefined);
    LOGGER.info(
      { turn_id: open.id.value, spared: this.session.live.spawnedBy(open.id.value).length },
      "interrupted the open turn for a rollback, as an unforced KillTurn does",
    );
    return open;
  }

  /**
   * RollBackSession's `restore_files` stop: every live item any of `turns`
   * spawned, transitively, through the forced kill's own stop. Answers what
   * was stopped.
   */
  async stopWorkSpawnedBy(turns: readonly string[]): Promise<readonly LiveWorkEntry[]> {
    const spawned = [...new Set(turns.flatMap((turn) => this.session.live.spawnedBy(turn)))];
    await this.stopWork(spawned);
    LOGGER.info(
      { turns, stopped: spawned.map((entry) => entry.taskId) },
      "stopped the detached work the rolled-back turns spawned",
    );
    return spawned;
  }

  /**
   * The open turn as a consumer may address it: never the shim's own keep-alive.
   *
   * A KEEP-ALIVE IS NOBODY'S TURN TO STOP. A consumer's stop or kill that lands
   * while only a keep-alive holds the slot (the consumer's own turn already
   * ended) finds nothing running, exactly as on an idle session. Interrupting
   * the keep-alive instead would end a send whose result the SDK declares no
   * attribution for, and naming it `not_the_open_turn` would tell the daemon a
   * keep-alive exists.
   *
   * TWO TURNS CAN BE SERVED AT ONCE: the send slot's real turn, and a turn the
   * vendor started on its own beside it. A kill names one, so the one it names
   * is answered; with none named, or none matching, the vendor-started turn —
   * the one RUNNING — is, as `SessionStarted.turn_in_flight` states it.
   */
  private servedTurn(requested = ""): OpenTurn | undefined {
    const slot = this.session.openTurn();
    const candidates = [this.session.adoptedTurn(), slot?.keepalive === true ? undefined : slot].filter(
      (turn): turn is OpenTurn => turn !== undefined,
    );
    return candidates.find((turn) => turn.id.value === requested) ?? candidates[0];
  }

  /**
   * Wait for the named turn's own `StartTurn` to settle, when one is in
   * flight. See `starting` for the race this closes and the run that found it.
   *
   * Bounded, and the bound expiring is SAID OUT LOUD rather than swallowed: a
   * start that never settles is a fault, and the kill then proceeds on what
   * the session actually holds, which is never worse than not having waited.
   *
   * A START WAITING BEHIND THE SHIM'S KEEP-ALIVE IS STILL JUST A START. The
   * kill waits for it exactly as for any other, over the start's own bound
   * plus the ordinary one, so the daemon sees what it always sees: the turn
   * opens, and the kill then interrupts it. Cutting the wait short here would
   * leave the start to open a turn the kill had already answered for.
   */
  private async awaitStartOf(turn: string): Promise<void> {
    const starting = this.starting;
    if (starting === undefined || starting.turn !== turn || turn === "") return;
    const budgetMs = starting.behindKeepalive
      ? this.session.keepaliveYieldBudgetMs + KILL_AWAITS_START_BUDGET_MS
      : KILL_AWAITS_START_BUDGET_MS;
    LOGGER.debug(
      { turn_id: turn, budget_ms: budgetMs },
      "KillTurn names the turn whose StartTurn is still being processed; waiting for the start to settle",
    );
    let timer: ReturnType<typeof setTimeout> | undefined;
    const expired = new Promise<"expired">((resolve) => {
      timer = setTimeout(() => resolve("expired"), budgetMs);
    });
    try {
      const outcome = await Promise.race([starting.settled.then(() => "settled" as const), expired]);
      if (outcome === "expired") {
        LOGGER.error(
          { turn_id: turn, budget_ms: budgetMs, detail: "StartTurn did not settle before the kill budget expired" },
          "a KillTurn waited out its budget for a StartTurn that never settled; killing against the session as it stands",
        );
      }
    } finally {
      if (timer !== undefined) clearTimeout(timer);
    }
  }

  /**
   * End what a CLOSED turn left running, under a FORCED kill.
   *
   * The same forced outcome as the open-turn path: the consumer's question
   * ("end this turn and its work") does not change because the agent already
   * stopped talking.
   */
  private async killSpawnedWork(
    turnId: string,
    spawned: readonly LiveWorkEntry[],
  ): Promise<shimv1.KillTurnResponse> {
    await this.stopWork(spawned);
    LOGGER.info(
      { turn_id: turnId, stopped: spawned.length },
      "killed the live work a closed turn left running",
    );
    return killTurnKilled(
      create(conversationv1.TurnKilledSchema, {
        how: {
          case: "forced",
          value: create(conversationv1.TurnKilledForcedSchema, {
            stoppedWork: this.session.live.workIds(spawned),
          }),
        },
      }),
    );
  }

  // -- DetachForeground -----------------------------------------------------

  /**
   * Ctrl-B.
   *
   * The pinned SDK's verb is `query.backgroundTasks(toolUseId)`, documented as
   * the equivalent of pressing Ctrl+B for the one foreground task that call
   * started: it MOVES that task to the background and answers whether it
   * moved one. This verb asks it, reports the move as detached (the
   * announcement rides the task stream), and refuses with the reason stated
   * when nothing was moved.
   */
  async detachForeground(
    request: shimv1.DetachForegroundRequest,
  ): Promise<shimv1.DetachForegroundResponse> {
    const unit = request.unit?.value ?? "";
    // A REQUEST NAMING NO UNIT IS INVALID INPUT, refused before anything else
    // reads it: `backgroundTasks` with no id backgrounds EVERY foreground task
    // (sdk.d.ts), so an empty unit must never reach the vendor. The route's
    // validation (`validateDetachForegroundRequest`) already refuses it; this
    // is the engine's own guard for any caller that skipped it.
    if (unit === "") {
      // THE CALLER IS TOLD LOUDLY (InvalidArgument); the record is debug, as
      // the validation layer's own refusal of the same input is.
      LOGGER.debug(
        { rpc: "DetachForeground", field: "detach_foreground.unit.value" },
        "refused a DetachForeground naming no unit as invalid input; the vendor was not asked",
      );
      throw invalidArgument("detach_foreground.unit.value: a DetachForeground must name the unit to move");
    }
    if (this.session.identity() === undefined) {
      return detachForegroundRefused({ kind: "noSession" }, "no session has been started on this shim");
    }
    const query = this.session.query();
    if (query === undefined) {
      return detachForegroundRefused({ kind: "alreadyConcluded" }, "the vendor query is dead");
    }
    const known = this.session.live.byToolUseId(unit);
    // THE REQUEST IS NOTED BEFORE IT IS MADE: the patch that moves the unit
    // reaches the fold through the message loop, possibly before this call
    // answers, and it must find the request already standing.
    this.session.noteUserDetach(unit);
    let live: boolean;
    try {
      live = await query.backgroundTasks(unit);
    } catch (err) {
      this.session.retireUserDetach(unit, "the vendor refused the request");
      throw err;
    }
    if (!live) this.session.retireUserDetach(unit, "the vendor moved nothing for the request");
    // THE FOREGROUND TABLE IS WHAT KEEPS THE FOUR REFUSALS APART. Without it
    // the engine can only tell "the vendor holds background work for this id"
    // from "it does not", and three of the four answers collapse onto
    // `unknown_unit` -- which tells a consumer to stop offering an affordance
    // for work that backgrounds itself routinely.
    const verdict = this.session.foreground.verdict(unit);
    LOGGER.logVerbose(
      { unit, vendor_holds_background: live, known_detached: known !== undefined, foreground: verdict.kind },
      "judging a DetachForeground against the foreground table",
    );
    // KIND BEFORE STATE: "this kind cannot be detached at all" stays true
    // whether or not the unit finished, and saying `already_concluded` for it
    // would invite the consumer to try again on the next one of its kind.
    if (verdict.kind === "not_detachable") {
      return detachForegroundRefused(
        { kind: "notDetachable" },
        `unit ${JSON.stringify(unit)} is of a kind that cannot be detached; ` +
          "the detachable kinds are subagent, bash, workflow and monitor",
      );
    }
    if (!live) {
      if (known !== undefined || verdict.kind === "settled") {
        return detachForegroundRefused(
          { kind: "alreadyConcluded" },
          `unit ${JSON.stringify(unit)} has no live background work`,
        );
      }
      if (verdict.kind === "unknown") {
        return detachForegroundRefused(
          { kind: "unknownUnit" },
          `no live unit is addressed by ${JSON.stringify(unit)}`,
        );
      }
    }
    // `backgroundTasks(unit)` IS THE VENDOR'S CTRL-B (sdk.d.ts): with a tool
    // use id it moves the one foreground task that call started to the
    // background, and answers `true` when it moved one, `false` only when the
    // id matched no FOREGROUND task. So `true` is the detachment, made at this
    // request; the patch announcing it rides the task stream (by_user, via
    // the note above). The live table's own `backgrounded` flag is a laggier
    // restatement (a later `background_tasks_changed`), so it is not required.
    //
    // A UNIT THIS SHIM HOLDS AS LIVE AND DETACHABLE THAT THE VENDOR MATCHED TO
    // NO FOREGROUND TASK is the one refusal left here: the vendor tracks no
    // foreground task for that call (not registered yet, or no longer in the
    // foreground), so nothing was moved. It is refused `not_in_foreground`
    // -- never `notDetachable`, which would say its kind cannot
    // detach at all and tell a consumer to stop offering an affordance for
    // work that backgrounds routinely.
    if (!live && verdict.kind === "live_detachable") {
      LOGGER.debug(
        { unit, gap: "no_vendor_foreground_task" },
        "refused DetachForeground because the vendor matched the unit to no foreground task, so nothing was moved",
      );
      return detachForegroundRefused(
        { kind: "notInForeground" },
        `unit ${JSON.stringify(unit)} is detachable in kind and in flight here, but the vendor tracks no ` +
          "foreground task for it, so backgroundTasks moved nothing",
      );
    }
    LOGGER.info({ unit }, "the vendor moved a foreground unit to the background at the user's request");
    return detachForegroundDetached();
  }

  // -- WatchAgent -----------------------------------------------------------

  /**
   * One agent's page then its tail, served FROM THE STORE.
   *
   * An unknown target closes the stream at the transport: a stream's response
   * type is the frame it carries, so it has no arm to say "refused".
   *
   * A FRESH AGENT IS NOT AN UNKNOWN ONE. The endpoint contract has the daemon
   * open the main agent's watch before any turn, and the store's row for that
   * agent is created by its FIRST WRITE — so the open races the write and loses
   * on every fresh bring-up. There the producer is the arbiter: `knowsAgent`
   * rides down as the record plane's licence to wait that race out, serving the
   * empty opening page the contract promises and standing the tail on the first
   * row. An id this shim never announced still gets the store's refusal, and
   * every other refusal (an unreachable store) is untouched.
   *
   * THE CONSUMER'S DEPARTURE IS OBSERVED, NOT INFERRED. `signal` aborts when
   * the transport closes the call. Without it this generator learned of a
   * departed consumer only when the adapter next wrote a frame onto the dead
   * stream (an `ERR_STREAM_DESTROYED` thrown back in), or never, when it sat
   * parked at a `yield` the adapter would not resume: the tail stayed
   * registered, and the teardown waited out its conclusion budget on a
   * stream nobody was reading. On abort the tail is closed and the
   * registration dropped at once, and nothing more is yielded.
   */
  async *watchAgent(
    request: shimv1.WatchAgentRequest,
    signal?: AbortSignal,
  ): AsyncIterable<shimv1.WatchAgentResponse> {
    const identity = this.session.identity();
    if (identity === undefined) throw notFound("no session has been started on this shim");
    const target = request.target ?? identity.agentId;
    let opened;
    try {
      // A CALLER THAT HEARD THE AGENT ANNOUNCED VOUCHES FOR IT (`expected`):
      // an announcement made by a shim before this one on the same session is
      // one this shim never saw, and its rows are still coming.
      opened = await this.session.persistence.openAgentPage(
        target,
        openingOf(request.opening),
        () => request.expected || this.session.knowsAgent(target),
      );
    } catch (err) {
      throw err instanceof PersistenceError
        ? notFound(`WatchAgent(${target.value}): ${err.message}`)
        : err;
    }
    // A STORE THAT REFUSES NOTHING still leaves the empty book ambiguous: it is
    // either an agent nothing has been written for yet or an id nobody ever
    // minted, and only the producer can tell those apart. An id this shim never
    // announced names no agent, and standing a tail on it would leave a
    // consumer watching forever for frames that can never come.
    //
    // A stream has no arm to say "refused" — its response type is the frame it
    // carries — so the refusal closes the stream at the transport.
    //
    // THE BOOK, NOT THE PAGE, IS WHAT IS JUDGED: a tail-only page is empty by
    // request and says nothing about the book, so the open reports separately
    // whether it found anything to show.
    if (opened.foundNothing && !request.expected && !this.session.knowsAgent(target)) {
      opened.close();
      LOGGER.debug(
        { agent_id: target.value },
        "refused WatchAgent because the record has no rows for an unannounced target",
      );
      throw notFound(
        `WatchAgent(${target.value}): no agent by that id has been announced by this session, and the ` +
          "record holds no rows under it",
      );
    }
    // THE CONCLUSION IS OBSERVED, BECAUSE ONLY IT MAKES AN ENDING LEGITIMATE.
    // The teardown concludes a watcher through the session's registry, so what
    // it holds is what learns of it; this handler otherwise cannot tell a tail
    // the teardown ended from a tail that ended under it, and those are the two
    // facts the record below exists to separate.
    let concluded = false;
    const watched: AgentPageSession = {
      page: opened.page,
      foundNothing: opened.foundNothing,
      tail: opened.tail,
      concludeThrough: (through) => {
        concluded = true;
        opened.concludeThrough(through);
      },
      servedThrough: () => opened.servedThrough(),
      openedOn: () => opened.openedOn(),
      close: () => {
        opened.close();
      },
    };
    const watcherEnded = this.session.watcherOpened(target, watched);
    let released = false;
    /** Drop the registration and stop following. Idempotent. */
    const release = (): void => {
      if (released) return;
      released = true;
      watcherEnded();
      opened.close();
    };
    let departed = false;
    const onDeparted = (): void => {
      departed = true;
      // info: a peer's departure is explained, never mourned (service/routes.ts);
      // it is still a stream ending mid-serve, which only the log can tell.
      LOGGER.info(
        { agent_id: target.value },
        "the WatchAgent consumer departed; its tail is closed and nothing more is written to it",
      );
      release();
    };
    if (signal?.aborted === true) {
      onDeparted();
    } else {
      signal?.addEventListener("abort", onDeparted, { once: true });
    }
    /**
     * How this stream ended. `consumer` until something else happens: a
     * generator abandoned at a `yield` runs its `finally` and nothing else, so
     * the case that writes no verdict of its own IS the consumer's departure.
     */
    let ending: "consumer" | "concluded" | "unasked" | "failed" = "consumer";
    try {
      if (departed) return;
      yield create(shimv1.WatchAgentResponseSchema, {
        frame: { case: "page", value: opened.page },
      });
      for await (const frame of opened.tail) {
        // A frame the tail handed over after the consumer left is owed to
        // nobody: writing it is exactly the write onto a destroyed stream.
        if (departed) break;
        // The tail's arms ARE the response's `entry` and `retired` arms: a
        // retirement reaches the daemon as the entry it last drew, converted
        // exactly as a served line, so it can remove it.
        switch (frame.case) {
          case "entry":
            yield create(shimv1.WatchAgentResponseSchema, { frame: { case: "entry", value: frame.value } });
            break;
          case "retired":
            yield create(shimv1.WatchAgentResponseSchema, { frame: { case: "retired", value: frame.value } });
            break;
        }
      }
      ending = departed ? "consumer" : concluded ? "concluded" : "unasked";
    } catch (error) {
      // The route's own boundary records this one, with its detail and stack;
      // a second error record here would be the same defect counted twice.
      // After a departure the error is the adapter's write onto the dead
      // stream, which the route classifies as the departure it is.
      ending = departed ? "consumer" : "failed";
      throw error;
    } finally {
      signal?.removeEventListener("abort", onDeparted);
      release();
      // EVERY ENDING OF A STANDING STREAM IS NAMED. A `WatchAgent` that ends
      // while the session lives is what the daemon reports as a severed link,
      // and it went unrecorded here at every level the shim runs at: the tail
      // fell out, this generator returned, and the route logged `completed` at
      // debug. Only a CONCLUDED tail may end on its own; anything else is the
      // stream ending under a consumer that was still owed frames.
      if (ending === "consumer" || ending === "failed") {
        LOGGER.debug(
          { agent_id: target.value, ending },
          ending === "failed"
            ? "the WatchAgent stream ended: it raised, and the route recorded why"
            : "the WatchAgent stream ended: its consumer stopped consuming it",
        );
      } else if (ending === "concluded") {
        LOGGER.info(
          { agent_id: target.value, ending },
          "the WatchAgent tail served everything its conclusion named and ended",
        );
      } else {
        LOGGER.error(
          {
            agent_id: target.value,
            detail: "the tail ran out with no conclusion and no close from this side",
          },
          "the WatchAgent tail ended without anything asking it to; the daemon will see a standing stream end while the session lives",
        );
      }
    }
  }

  // -- WatchBash / StopBash -------------------------------------------------

  /** Follow one backgrounded shell: its start, the sidecar-fed tail, its terminal. */
  async *watchBash(request: shimv1.WatchBashRequest): AsyncIterable<shimv1.WatchBashResponse> {
    const work = request.work;
    if (work === undefined) throw notFound("WatchBash reached the engine with no work id");
    // A REFUSAL CAN SURFACE FROM THE ITERATION, not only from the open: the
    // store's own stream is what refuses, and its first frame is pulled when
    // the tail is read. Both are mapped, or the transport answers a bare
    // `internal error` for a refusal the shim understood perfectly well.
    const watcherEnded = this.session.bashWatcherOpened(work);
    try {
      // THE FIRST FRAME IS OWED AT ONCE, AND NEVER WAITED FOR. The shim writes
      // a run's start ahead of its announcement, but a consumer opens the
      // stream the instant it hears of the run, which can be before the writer
      // has landed that row. Making the start DURABLE first is the barrier: the
      // same write identity, absorbed by the store if it already landed and
      // landed behind the original if not. After it the store holds the run's
      // first row, so the open below is answered with `start` — and a run the
      // store still holds no row for is WAITED on when this shim holds it live
      // (the sidecar writes its rows from its spool), and refused otherwise,
      // as the contract says of anything that is not a live shell.
      const start = this.session.shellRunStart(work);
      if (start !== undefined) await this.session.persistence.writeDurable([start]);
      // THE STORE WAITS FOR A RUN WHOSE ROWS ARE COMING: one this shim holds
      // live or watched retire (its rows may all be the sidecar's, still to be
      // read from its spool), or one the caller heard announced (`expected`),
      // possibly by a shim before this one. A wait, never a refusal the caller
      // must re-ask on a timer.
      const awaitFirstRow =
        request.expected ||
        this.session.live.byToolUseId(work.value) !== undefined ||
        this.session.live.retired(work.value);
      const run = await this.session.persistence.openBashRun(work, { awaitFirstRow });
      for await (const frame of run) {
        yield create(shimv1.WatchBashResponseSchema, { bash: frame });
      }
    } catch (err) {
      if (err instanceof PersistenceError && err.kind === "store_unavailable") {
        LOGGER.info(
          { work_id: work.value, detail: err.message },
          "WatchBash could not be served: the store stayed unreachable through the read retry schedule",
        );
        throw storeUnavailable(`WatchBash(${work.value}): ${err.message}`);
      }
      if (err instanceof PersistenceError) {
        LOGGER.debug(
          { work_id: work.value, kind: err.kind },
          "WatchBash refused",
        );
        throw notFound(`WatchBash(${work.value}): ${err.message}`);
      }
      throw err;
    } finally {
      watcherEnded();
    }
  }

  /** Kill a backgrounded shell — the only input a process takes. */
  async stopBash(request: shimv1.StopBashRequest): Promise<shimv1.StopBashResponse> {
    const work = request.work;
    if (work === undefined) throw new Error("shim turn: StopBash reached the engine with no work id");
    // A HANDLE NAMES THE SPAWNING CALL (ruling, landing 3), not the vendor's
    // task id — so the resolution is by tool_use_id, and the task id it finds is
    // the internal address `stopTask` wants.
    const entry = this.session.live.byToolUseId(work.value);
    if (entry === undefined) {
      // TWO REASONS FOR ONE MISS, and the arms mean different things. A handle
      // the table watched RETIRE names a shell that ended, which is what
      // `already_ended` says; a handle it never knew names nothing at all.
      if (this.session.live.retired(work.value)) {
        LOGGER.debug({ work_id: work.value }, "StopBash refused: the shell already ended");
        return stopBashRefused(
          { kind: "alreadyEnded" },
          `the shell addressed by ${JSON.stringify(work.value)} has already ended`,
        );
      }
      LOGGER.debug({ work_id: work.value }, "StopBash refused: no live shell carries this handle");
      return stopBashRefused(
        { kind: "unknownWork" },
        `no live detached work is addressed by ${JSON.stringify(work.value)}`,
      );
    }
    const query = this.session.query();
    if (query === undefined) {
      return stopBashRefused({ kind: "alreadyEnded" }, "the vendor query is dead; the run cannot still be live");
    }
    await query.stopTask(entry.taskId);
    // THE STOP WAS OURS, SO ITS TERMINAL IS OURS. The spool's `EXIT=143` line
    // is all the sidecar can see, and read alone it says "exited 143" — only
    // this shim knows a user asked for the kill, which is what
    // `interrupted.by_user` states. The row shares the run's terminal upsert
    // key, so a sidecar row for the same run supersedes rather than duplicates.
    this.session.concludeStoppedRuns([entry]);
    LOGGER.info({ work_id: work.value }, "stopped a detached shell run");
    return stopBashStopped();
  }

  /** The state a detaching shim hands over (engine/carry.ts). */
  carry() {
    return { started: this.started };
  }

  /** Take over the state {@link carry} answered in the shim before this one. */
  adopt(carried: ReturnType<TurnEngine["carry"]>): void {
    ({ started: this.started } = carried);
  }
}
