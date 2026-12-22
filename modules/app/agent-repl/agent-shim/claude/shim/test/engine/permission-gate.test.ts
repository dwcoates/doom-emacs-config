/**
 * The one vendor gate: two meanings, one mechanism.
 *
 * WHAT THIS GUARDS: that the vendor is never left blocked and never told
 * something the user did not say. The two failure modes being excluded are an
 * unresolved `canUseTool` promise (which wedges the vendor process outright)
 * and an unvalidated echo (which would have the shim choose an option on the
 * user's behalf — the one outcome a permission gate must never produce).
 */
import { create } from "@bufbuild/protobuf";
import { describe, expect, it } from "vitest";
import { overTheWire } from "../over-the-wire.js";
import { logRecordsSince, logSinkMark } from "../log-records.js";
import { conversationv1 } from "../../src/proto.js";
import { DENIED_WITHOUT_REASON } from "../../src/engine/deny-result.js";
import { logRecordsSince, logSinkMark } from "../log-records.js";
import type { PersistEntry } from "../../src/store/persistence.js";
import type { PermissionResultLike, PermissionUpdateLike, SdkMessage } from "../../src/sdk/types.js";
import {
  ASK_USER_QUESTION_TOOL,
  DEFAULT_PERMISSION_MODE,
  fromStanding,
  fromVendorPermissionMode,
  PermissionGate,
  UNATTENDED_DENIAL,
  toQuestionBatch,
  toStanding,
  toVendorAnswers,
  toVendorPermissionMode,
  validateAnswers,
} from "../../src/engine/permission-gate.js";

const AGENT = create(conversationv1.AgentIdSchema, { value: "agent-1" });

/** The one subagent this session has announced. */
const SUBAGENT = create(conversationv1.AgentIdSchema, { value: "agent-sub" });

function gateWith(
  keepalive: (agentId: conversationv1.AgentId) => boolean = () => false,
  turn: (agentId: conversationv1.AgentId) => conversationv1.TurnId | undefined = () => undefined,
  nowMs: () => number = () => 1000,
  unattended: () => boolean = () => false,
  remoteControl: () => boolean = () => false,
): {
  gate: PermissionGate;
  written: PersistEntry[];
  modes: conversationv1.AgentPermissionMode[];
  /** How many entries were recorded when each onAskOpened was told. */
  asksOpened: number[];
} {
  const written: PersistEntry[] = [];
  const modes: conversationv1.AgentPermissionMode[] = [];
  const asksOpened: number[] = [];
  const gate = new PermissionGate({
    mainAgentId: () => AGENT,
    agentFor: (vendorAgentId) => (vendorAgentId === SUBAGENT.value ? SUBAGENT : undefined),
    persist: (entries) => written.push(...entries),
    keepalive,
    turn,
    nowMs,
    onPermissionModeSet: (mode) => modes.push(mode),
    onAskOpened: () => asksOpened.push(written.length),
    unattended,
    remoteControl,
  });
  return { gate, written, modes, asksOpened };
}

const QUESTION_INPUT = {
  questions: [
    {
      question: "What type of pizza do you want?",
      header: "Pizza",
      multiSelect: false,
      options: [
        { label: "Pepperoni", description: "spicy cured meat" },
        { label: "Margherita", description: "fresh basil" },
      ],
    },
  ],
};

function callOptions(overrides: Record<string, unknown> = {}): Parameters<PermissionGate["canUseTool"]>[2] {
  return {
    signal: new AbortController().signal,
    toolUseID: "toolu_1",
    requestId: "req_1",
    ...overrides,
  };
}

function answers(chosen: string[], freeText?: string): conversationv1.AgentQuestionAnswers {
  return create(conversationv1.AgentQuestionAnswersSchema, {
    answers: [
      create(conversationv1.AgentQuestionSelectionSchema, {
        question: create(conversationv1.AgentQuestionTextSchema, {
          text: "What type of pizza do you want?",
        }),
        chosen: chosen.map((label) =>
          create(conversationv1.AgentQuestionChoiceSchema, {
            label: create(conversationv1.AgentQuestionOptionLabelSchema, { label }),
          }),
        ),
        ...(freeText === undefined
          ? {}
          : { freeText: create(conversationv1.AgentQuestionFreeTextSchema, { text: freeText }) }),
      }),
    ],
  });
}

describe("permission mode, both ways", () => {
  const cases: [conversationv1.AgentPermissionMode["mode"]["case"], string][] = [
    ["default", "default"],
    ["acceptEdits", "acceptEdits"],
    ["bypass", "bypassPermissions"],
    ["plan", "plan"],
    ["dontAsk", "dontAsk"],
    ["auto", "auto"],
  ];
  for (const [arm, vendor] of cases) {
    it(`maps ${String(arm)} to the vendor's ${vendor}`, () => {
      expect(toVendorPermissionMode(fromVendorPermissionMode(vendor as never))).toBe(vendor);
    });
  }

  it("maps the vendor's auto onto the auto arm", () => {
    expect(fromVendorPermissionMode("auto").mode.case).toBe("auto");
  });

  it("maps the auto arm onto the vendor's auto", () => {
    expect(
      toVendorPermissionMode(
        create(conversationv1.AgentPermissionModeSchema, {
          mode: { case: "auto", value: create(conversationv1.AgentPermissionModeAutoSchema, {}) },
        }),
      ),
    ).toBe("auto");
  });

  it("names auto as the mode a session runs under when nothing states one", () => {
    expect(DEFAULT_PERMISSION_MODE).toBe("auto");
  });

  it("refuses a mode with no arm rather than sending a default the caller did not ask for", () => {
    expect(() => toVendorPermissionMode(create(conversationv1.AgentPermissionModeSchema, {}))).toThrow(
      /no arm set/,
    );
  });
});

describe("the standing token", () => {
  const suggestions: PermissionUpdateLike[] = [
    { type: "addRules", destination: "userSettings", behavior: "allow", rules: [{ toolName: "Bash", ruleContent: "git status" }] },
  ];

  it("states the rule typed, so a consumer can SAY what the grant would do", () => {
    const standing = toStanding(suggestions);

    expect(standing.changes[0]?.change.case).toBe("addRules");
  });

  it("round-trips back to the vendor's own vocabulary", () => {
    expect(fromStanding(toStanding(suggestions))).toEqual(suggestions);
  });

  it("round-trips a mode change", () => {
    const update: PermissionUpdateLike[] = [{ type: "setMode", destination: "session", mode: "acceptEdits" }];

    expect(fromStanding(toStanding(update))).toEqual(update);
  });

  it("round-trips added directories", () => {
    const update: PermissionUpdateLike[] = [
      { type: "addDirectories", destination: "localSettings", directories: ["/tmp/x"] },
    ];

    expect(fromStanding(toStanding(update))).toEqual(update);
  });
});

describe("the question batch", () => {
  it("reads the asked question and its header", () => {
    const batch = toQuestionBatch(QUESTION_INPUT);

    expect([batch.questions[0]?.question?.text, batch.questions[0]?.header]).toEqual([
      "What type of pizza do you want?",
      "Pizza",
    ]);
  });

  it("reads a single-select as single-select", () => {
    expect(toQuestionBatch(QUESTION_INPUT).questions[0]?.choices.case).toBe("singleSelect");
  });

  it("reads a multi-select as multi-select", () => {
    const input = { questions: [{ ...QUESTION_INPUT.questions[0], multiSelect: true }] };

    expect(toQuestionBatch(input).questions[0]?.choices.case).toBe("multiSelect");
  });

  it("refuses an input with no questions array rather than asking a question nobody asked", () => {
    expect(() => toQuestionBatch({})).toThrow(/carries no `questions` array/);
  });
});

describe("serializing answers for the vendor", () => {
  it("keys the answer by the question TEXT", () => {
    expect(toVendorAnswers(answers(["Pepperoni"]))).toEqual({
      "What type of pizza do you want?": "Pepperoni",
    });
  });

  it("comma-joins a multi-select", () => {
    expect(toVendorAnswers(answers(["Pepperoni", "Margherita"]))["What type of pizza do you want?"]).toBe(
      "Pepperoni, Margherita",
    );
  });

  it("puts the free text LAST, which is the residue rule's inverse", () => {
    expect(toVendorAnswers(answers(["Pepperoni"], "extra cheese"))["What type of pizza do you want?"]).toBe(
      "Pepperoni, extra cheese",
    );
  });
});

describe("validating an echo", () => {
  const batch = toQuestionBatch(QUESTION_INPUT);

  it("accepts an answer that names an asked question and one of its options", () => {
    expect(validateAnswers(batch, answers(["Pepperoni"]))).toBeUndefined();
  });

  it("refuses an answer to a question that is not open", () => {
    const other = create(conversationv1.AgentQuestionAnswersSchema, {
      answers: [
        create(conversationv1.AgentQuestionSelectionSchema, {
          question: create(conversationv1.AgentQuestionTextSchema, { text: "something else" }),
        }),
      ],
    });

    expect(validateAnswers(batch, other)).toMatch(/is open/);
  });

  it("refuses a label that is not one of the question's options", () => {
    expect(validateAnswers(batch, answers(["Anchovy"]))).toMatch(/is not an option/);
  });

  it("refuses two choices on a single-select", () => {
    expect(validateAnswers(batch, answers(["Pepperoni", "Margherita"]))).toMatch(/single-select/);
  });

  it("accepts a free text with no chosen label, because free text is by definition not an option", () => {
    expect(validateAnswers(batch, answers([], "none of these"))).toBeUndefined();
  });
});

describe("a question through the gate", () => {
  it("writes the start frame under the ask's own tool_use_id", async () => {
    const { gate, written } = gateWith();
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();

    expect(written[0]?.upsertKey).toBe("question:toolu_1");
  });

  it("BLOCKS until it is answered", async () => {
    const { gate } = gateWith();
    let settled = false;
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions()).then(() => {
      settled = true;
    });
    await Promise.resolve();

    expect(settled).toBe(false);
  });

  it("resolves with the answers keyed the vendor's way", async () => {
    const { gate } = gateWith();
    const pending = gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();

    gate.answerQuestion(create(conversationv1.AgentQuestionIdSchema, { value: "toolu_1" }), answers(["Pepperoni"]));

    const result = (await pending) as Extract<PermissionResultLike, { behavior: "allow" }>;
    expect(result.updatedInput?.answers).toEqual({ "What type of pizza do you want?": "Pepperoni" });
  });

  it("settles the unit with the answered outcome", async () => {
    const { gate, written } = gateWith();
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();

    gate.answerQuestion(create(conversationv1.AgentQuestionIdSchema, { value: "toolu_1" }), answers(["Pepperoni"]));

    const settled = written[1]?.item;
    const question =
      settled?.kind === "frame" && settled.frame.result.case === "update"
        ? settled.frame.result.value.update
        : undefined;
    expect(question?.case === "question" && question.value.result.case === "success"
      ? question.value.result.value.outcome.case
      : undefined).toBe("answered");
  });

  it("refuses an answer for a question that is not open", () => {
    const { gate } = gateWith();

    expect(gate.answerQuestion(create(conversationv1.AgentQuestionIdSchema, { value: "nope" }), answers(["Pepperoni"]))).toBe(
      "no_open_ask",
    );
  });

  it("refuses an answer naming a DIFFERENT open question as answer_mismatch", async () => {
    const { gate } = gateWith();
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();

    expect(
      gate.answerQuestion(
        create(conversationv1.AgentQuestionIdSchema, { value: "nobody-asked" }),
        answers(["Pepperoni"]),
      ),
    ).toBe("answer_mismatch");
  });

  it("refuses a mismatched echo rather than guessing", async () => {
    const { gate } = gateWith();
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();

    expect(
      gate.answerQuestion(create(conversationv1.AgentQuestionIdSchema, { value: "toolu_1" }), answers(["Anchovy"])),
    ).toBe("answer_mismatch");
  });

  it("leaves the vendor blocked after a mismatched echo, so the ask can still be answered", async () => {
    const { gate } = gateWith();
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();
    gate.answerQuestion(create(conversationv1.AgentQuestionIdSchema, { value: "toolu_1" }), answers(["Anchovy"]));

    expect(gate.pendingCount).toBe(1);
  });
});

// A MULTI-SELECT ANSWER IS A LIST END TO END. `chosen` is a repeated field, and
// the vendor's one-string-per-question join happens EXACTLY ONCE, in the
// `updatedInput` this gate hands the SDK. The frame this gate settles the ask
// with keeps the list — nothing downstream re-derives it from the joined string,
// which question.proto's retired tag 4 says cannot be split back.
describe("the settled ask keeps the picks as a list", () => {
  const MULTI_INPUT = {
    questions: [
      {
        question: "Which suites should run?",
        header: "Suites",
        multiSelect: true,
        options: [
          { label: "Unit", description: "the vitest suites" },
          { label: "Integration", description: "the shim.v1 suite" },
          { label: "Elisp, batch", description: "the ert suites" },
        ],
      },
    ],
  };

  function multiAnswers(chosen: string[]): conversationv1.AgentQuestionAnswers {
    return create(conversationv1.AgentQuestionAnswersSchema, {
      answers: [
        create(conversationv1.AgentQuestionSelectionSchema, {
          question: create(conversationv1.AgentQuestionTextSchema, { text: "Which suites should run?" }),
          chosen: chosen.map((label) =>
            create(conversationv1.AgentQuestionChoiceSchema, {
              label: create(conversationv1.AgentQuestionOptionLabelSchema, { label }),
            }),
          ),
        }),
      ],
    });
  }

  async function settledChosen(chosen: string[]): Promise<string[]> {
    const { gate, written } = gateWith();
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, MULTI_INPUT, callOptions());
    await Promise.resolve();

    gate.answerQuestion(create(conversationv1.AgentQuestionIdSchema, { value: "toolu_1" }), multiAnswers(chosen));

    const settled = written[1]?.item;
    const update =
      settled?.kind === "frame" && settled.frame.result.case === "update"
        ? settled.frame.result.value.update
        : undefined;
    if (update?.case !== "question" || update.value.result.case !== "success") {
      throw new Error("the ask did not settle on its success arm");
    }
    const outcome = update.value.result.value.outcome;
    if (outcome.case !== "answered") {
      throw new Error("the ask did not settle as answered");
    }
    return outcome.value.answers[0]?.chosen.map((choice) => choice.label?.label ?? "") ?? [];
  }

  it("settles two picks as TWO chosen labels", async () => {
    expect(await settledChosen(["Unit", "Integration"])).toEqual(["Unit", "Integration"]);
  });

  it("settles one pick as one chosen label", async () => {
    expect(await settledChosen(["Unit"])).toEqual(["Unit"]);
  });

  it("keeps a label that CONTAINS a comma as one pick, never split at it", async () => {
    expect(await settledChosen(["Elisp, batch"])).toEqual(["Elisp, batch"]);
  });
});

/** The user denial the last written frame records, or absence. */
function deniedByUser(written: PersistEntry[]): conversationv1.AgentPermissionDeniedByUser | undefined {
  const item = written.at(-1)?.item;
  const update = item?.kind === "frame" && item.frame.result.case === "update" ? item.frame.result.value.update : undefined;
  const success = update?.case === "permission" && update.value.result.case === "success" ? update.value.result.value : undefined;
  const by = success?.decision.case === "denied" ? success.decision.value.by : undefined;
  return by?.case === "user" ? by.value : undefined;
}

/** `reason_given` of each user-denial record since `mark`. */
function deniedRecords(mark: number): unknown[] {
  return logRecordsSince(mark)
    .filter((record) => record.message === "denied a tool call by the user")
    .map((record) => record.context["reason_given"]);
}

describe("a permission through the gate", () => {
  it("keys the ask by the GATED call, so consent joins the work it gates", async () => {
    const { gate, written } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    expect(written[0]?.upsertKey).toBe("permission:toolu_1");
  });

  it("uses the VENDOR's own prompt wording", async () => {
    const { gate, written } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions({ title: "Run a command", displayName: "Bash", description: "git status" }));
    await Promise.resolve();

    const item = written[0]?.item;
    const update =
      item?.kind === "frame" && item.frame.result.case === "update" ? item.frame.result.value.update : undefined;
    const start =
      update?.case === "permission" && update.value.result.case === "start" ? update.value.result.value : undefined;
    expect([start?.prompt?.title, start?.prompt?.displayName, start?.prompt?.description]).toEqual([
      "Run a command",
      "Bash",
      "git status",
    ]);
  });

  it("states the trigger's blocked path when the vendor named one", async () => {
    const { gate, written } = gateWith();
    void gate.canUseTool("Write", {}, callOptions({ blockedPath: "/etc/passwd" }));
    await Promise.resolve();

    const item = written[0]?.item;
    const update =
      item?.kind === "frame" && item.frame.result.case === "update" ? item.frame.result.value.update : undefined;
    const start =
      update?.case === "permission" && update.value.result.case === "start" ? update.value.result.value : undefined;
    expect(start?.trigger?.blockedPath?.path).toBe("/etc/passwd");
  });

  it("leaves the trigger unset when the vendor stated no trigger facts", async () => {
    const { gate, written } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    const item = written[0]?.item;
    const update =
      item?.kind === "frame" && item.frame.result.case === "update" ? item.frame.result.value.update : undefined;
    const start =
      update?.case === "permission" && update.value.result.case === "start" ? update.value.result.value : undefined;
    expect(start?.trigger).toBeUndefined();
  });

  it("allows once without sending the vendor any standing rules", async () => {
    const { gate } = gateWith();
    const pending = gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: {
          case: "allowed",
          value: create(conversationv1.AgentPermissionAllowedSchema, {
            scope: { case: "once", value: create(conversationv1.AgentPermissionAllowedOnceSchema, {}) },
          }),
        },
      }),
    );

    expect(await pending).toEqual({ behavior: "allow" });
  });

  it("echoes a standing grant back to the vendor as updatedPermissions", async () => {
    const { gate } = gateWith();
    // The ask OFFERS the standing the decision below echoes: a grant is
    // validated against the offer, so an ask with no suggestions can only
    // produce a once-allow.
    const pending = gate.canUseTool("Bash", {}, callOptions({ suggestions: [{ type: "addRules", destination: "session", behavior: "allow", rules: [{ toolName: "Bash" }] }] }));
    await Promise.resolve();

    gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: {
          case: "allowed",
          value: create(conversationv1.AgentPermissionAllowedSchema, {
            scope: {
              case: "standing",
              value: create(conversationv1.AgentPermissionAllowedStandingSchema, {
                standing: toStanding([
                  { type: "addRules", destination: "session", behavior: "allow", rules: [{ toolName: "Bash" }] },
                ]),
              }),
            },
          }),
        },
      }),
    );

    const result = (await pending) as Extract<PermissionResultLike, { behavior: "allow" }>;
    expect(result.updatedPermissions).toEqual([
      { type: "addRules", destination: "session", behavior: "allow", rules: [{ toolName: "Bash" }] },
    ]);
  });

  it("restates a standing grant's mode change to the session", async () => {
    const { gate, modes } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions({ suggestions: [{ type: "setMode", destination: "session", mode: "acceptEdits" }] }));
    await Promise.resolve();

    gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: {
          case: "allowed",
          value: create(conversationv1.AgentPermissionAllowedSchema, {
            scope: {
              case: "standing",
              value: create(conversationv1.AgentPermissionAllowedStandingSchema, {
                standing: toStanding([{ type: "setMode", destination: "session", mode: "acceptEdits" }]),
              }),
            },
          }),
        },
      }),
    );

    expect(modes[0]?.mode.case).toBe("acceptEdits");
  });

  it("refuses a standing grant the ask never offered as answer_mismatch", async () => {
    // THE STANDING IS AN ECHO TOKEN. An ask with no suggestions offered no
    // standing at all, so a grant carrying one is an answer to a question the
    // gate is not holding — and accepting it would install rules the vendor
    // never proposed.
    const { gate, modes } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    const outcome = gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: {
          case: "allowed",
          value: create(conversationv1.AgentPermissionAllowedSchema, {
            scope: {
              case: "standing",
              value: create(conversationv1.AgentPermissionAllowedStandingSchema, {
                standing: toStanding([{ type: "setMode", destination: "session", mode: "acceptEdits" }]),
              }),
            },
          }),
        },
      }),
    );

    expect([outcome, modes.length]).toEqual(["answer_mismatch", 0]);
  });

  it("refuses a standing grant ALTERED from the offer as answer_mismatch", async () => {
    // The offer is one add-rule; the grant appends a set_mode. A gate that
    // accepted the difference would let a caller change the session's
    // permission mode through a grant nobody offered.
    const { gate, modes } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions({ suggestions: [{ type: "addRules", destination: "session", behavior: "allow", rules: [{ toolName: "Bash" }] }] }));
    await Promise.resolve();

    const outcome = gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: {
          case: "allowed",
          value: create(conversationv1.AgentPermissionAllowedSchema, {
            scope: {
              case: "standing",
              value: create(conversationv1.AgentPermissionAllowedStandingSchema, {
                standing: toStanding([{ type: "addRules", destination: "session", behavior: "allow", rules: [{ toolName: "Bash" }] }, { type: "setMode", destination: "session", mode: "acceptEdits" }]),
              }),
            },
          }),
        },
      }),
    );

    expect([outcome, modes.length]).toEqual(["answer_mismatch", 0]);
  });

  it("denies with the user's own message", async () => {
    const { gate } = gateWith();
    const pending = gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: {
          case: "denied",
          value: create(conversationv1.AgentPermissionDeniedByUserSchema, { message: "not that one" }),
        },
      }),
    );

    expect(await pending).toEqual({ behavior: "deny", message: "not that one" });
  });

  it.each([
    ["no reason", {}],
    ["a blank reason", { message: "  " }],
    ["an empty reason", { message: "" }],
  ])("denies with %s by telling the model none was given, and records none", async (_name, fields) => {
    // Arrange.
    const { gate, written } = gateWith();
    const pending = gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();
    const mark = logSinkMark();

    // Act.
    gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: { case: "denied", value: create(conversationv1.AgentPermissionDeniedByUserSchema, fields) },
      }),
    );

    // Assert.
    expect(await pending).toEqual({ behavior: "deny", message: DENIED_WITHOUT_REASON });
    expect(deniedByUser(written)?.message).toBeUndefined();
    expect(deniedRecords(mark)).toEqual([false]);
  });

  it("records that a denial's reason was given", async () => {
    const { gate, written } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();
    const mark = logSinkMark();

    gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: { case: "denied", value: create(conversationv1.AgentPermissionDeniedByUserSchema, { message: "no" }) },
      }),
    );

    expect([deniedByUser(written)?.message, deniedRecords(mark)]).toEqual(["no", [true]]);
  });

  it("never stands an ask down with an empty message", async () => {
    const { gate } = gateWith();
    const pending = gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    gate.standDown("", "denied");

    expect(await pending).toEqual({ behavior: "deny", message: DENIED_WITHOUT_REASON });
  });

  it("refuses a decision for a permission that is not open", () => {
    const { gate } = gateWith();

    expect(
      gate.decidePermission(
        create(conversationv1.AgentPermissionDecisionSchema, {
          ask: create(conversationv1.AgentPermissionIdSchema, { value: "nope" }),
          decision: {
            case: "denied",
            value: create(conversationv1.AgentPermissionDeniedByUserSchema, { message: "x" }),
          },
        }),
      ),
    ).toBe("no_open_ask");
  });

  it("refuses a decision naming a DIFFERENT open permission as answer_mismatch", async () => {
    // The two arms are different facts: no_open_ask means there is nothing to
    // answer, answer_mismatch means the daemon should answer the ask in hand.
    const { gate } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    expect(
      gate.decidePermission(
        create(conversationv1.AgentPermissionDecisionSchema, {
          ask: create(conversationv1.AgentPermissionIdSchema, { value: "an-id-nobody-asked-under" }),
          decision: {
            case: "denied",
            value: create(conversationv1.AgentPermissionDeniedByUserSchema, { message: "x" }),
          },
        }),
      ),
    ).toBe("answer_mismatch");
  });
});

describe("what the fold is told about an open ask", () => {
  it("names a pending permission", async () => {
    const { gate } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    expect(gate.pendingAsk("toolu_1")).toEqual({ kind: "permission" });
  });

  it("names a pending question", async () => {
    const { gate } = gateWith();
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();

    expect(gate.pendingAsk("toolu_1")).toEqual({ kind: "question" });
  });

  it("answers absence for a call with no open ask — the by_policy discriminator", () => {
    expect(gateWith().gate.pendingAsk("toolu_9")).toBeUndefined();
  });
});

describe("standing down", () => {
  it("RESOLVES a pending permission as denied", async () => {
    const { gate } = gateWith();
    const pending = gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    gate.standDown("the session was killed", "abandoned");

    expect(await pending).toEqual({ behavior: "deny", message: "the session was killed" });
  });

  it("RESOLVES a pending question as denied", async () => {
    const { gate } = gateWith();
    const pending = gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();

    gate.standDown("the session was killed", "abandoned");

    expect(await pending).toEqual({ behavior: "deny", message: "the session was killed" });
  });

  it("settles a stood-down question as UNANSWERED", async () => {
    const { gate, written } = gateWith();
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();

    gate.standDown("x", "denied");

    const settled = written[1]?.item;
    const update =
      settled?.kind === "frame" && settled.frame.result.case === "update"
        ? settled.frame.result.value.update
        : undefined;
    expect(update?.case === "question" && update.value.result.case === "success"
      ? update.value.result.value.outcome.case
      : undefined).toBe("unanswered");
  });

  it.each([
    { name: "a question", tool: ASK_USER_QUESTION_TOOL, input: QUESTION_INPUT, kind: "question", arm: "abandoned" },
    { name: "a consent ask", tool: "Bash", input: {}, kind: "permission", arm: "abandoned" },
  ])("settles $name stood down by an ending session as ABANDONED", async ({ tool, input, kind, arm }) => {
    const { gate, written } = gateWith();
    void gate.canUseTool(tool, input, callOptions());
    await Promise.resolve();

    gate.standDown("SIGTERM", "abandoned");

    const settled = written[1]?.item;
    const update =
      settled?.kind === "frame" && settled.frame.result.case === "update"
        ? settled.frame.result.value.update
        : undefined;
    expect(update?.case).toBe(kind);
    const outcome =
      update?.case === "question" && update.value.result.case === "success"
        ? update.value.result.value.outcome.case
        : update?.case === "permission" && update.value.result.case === "success"
          ? update.value.result.value.decision.case
          : undefined;
    expect(outcome).toBe(arm);
  });

  it("settles a consent ask stood down by a stop as the user's DENIAL", async () => {
    const { gate, written } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    gate.standDown("the main agent was stopped", "denied");

    const settled = written[1]?.item;
    const update =
      settled?.kind === "frame" && settled.frame.result.case === "update"
        ? settled.frame.result.value.update
        : undefined;
    expect(update?.case === "permission" && update.value.result.case === "success"
      ? update.value.result.value.decision.case
      : undefined).toBe("denied");
  });

  it("still RESOLVES the vendor's callback as denied when it settles the ask abandoned", async () => {
    const { gate } = gateWith();
    const pending = gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    gate.standDown("SIGTERM", "abandoned");

    expect(await pending).toEqual({ behavior: "deny", message: "SIGTERM" });
  });

  it("reports how many callbacks it unwedged", async () => {
    const { gate } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions());
    void gate.canUseTool("Write", {}, callOptions({ toolUseID: "toolu_2" }));
    await Promise.resolve();

    expect(gate.standDown("x", "denied")).toBe(2);
  });

  it("leaves nothing pending", async () => {
    const { gate } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();
    gate.standDown("x", "denied");

    expect(gate.pendingCount).toBe(0);
  });
});

/**
 * noteVendorDenial / deniedCall: the memory of a denial the GATE did not
 * itself decide (a vendor `permission_denied` record the fold relays), kept
 * so `deniedCall` answers the same regardless of which half of the shim saw
 * it. Session wiring routes `session.deniedCall` to `gate.deniedCall` and
 * calls `gate.noteVendorDenial` on a relayed denial, but no unit scenario
 * currently exercises that vendor-denial path, so neither method had ever
 * run in the unit suite.
 */
describe("noteVendorDenial and deniedCall", () => {
  it("is not denied before any denial is noted", () => {
    const { gate } = gateWith();

    expect(gate.deniedCall("toolu_1")).toBe(false);
  });

  it("remembers a vendor denial the gate never asked about", () => {
    const { gate } = gateWith();

    gate.noteVendorDenial("toolu_1");

    expect(gate.deniedCall("toolu_1")).toBe(true);
    expect(gate.deniedCall("toolu_2")).toBe(false);
  });

  it("ignores an empty tool_use_id", () => {
    const { gate } = gateWith();

    gate.noteVendorDenial("");

    expect(gate.deniedCall("")).toBe(false);
  });
});

describe("whose book an ask lands on", () => {
  it("writes a permission ask on the SUBAGENT that raised it", async () => {
    // Arrange.
    const { gate, written } = gateWith();

    // Act.
    void gate.canUseTool("Bash", { command: "ls" }, callOptions({ agentID: SUBAGENT.value }));
    await Promise.resolve();

    // Assert.
    expect(written[0]?.agentId?.value).toBe(SUBAGENT.value);
  });

  it("writes a question on the SUBAGENT that raised it", async () => {
    // Arrange.
    const { gate, written } = gateWith();

    // Act.
    void gate.canUseTool(
      ASK_USER_QUESTION_TOOL,
      QUESTION_INPUT,
      callOptions({ agentID: SUBAGENT.value }),
    );
    await Promise.resolve();

    // Assert.
    expect(written[0]?.agentId?.value).toBe(SUBAGENT.value);
  });

  it("leaves a backgrounded subagent's ask untagged while the main agent's keep-alive runs", async () => {
    // Arrange: the keep-alive is the running vendor turn, and it did not spawn
    // the subagent that asks.
    const { gate, written } = gateWith((agentId) => agentId.value === AGENT.value);

    // Act.
    void gate.canUseTool("Bash", { command: "ls" }, callOptions({ agentID: SUBAGENT.value }));
    await Promise.resolve();

    // Assert.
    expect(written[0]?.keepalive).toBe(false);
  });

  it("tags an ask the keep-alive's own turn raised", async () => {
    // Arrange.
    const { gate, written } = gateWith((agentId) => agentId.value === AGENT.value);

    // Act.
    void gate.canUseTool("Bash", { command: "ls" }, callOptions());
    await Promise.resolve();

    // Assert.
    expect(written[0]?.keepalive).toBe(true);
  });

  it("stamps an ask with the turn the session names for its book", async () => {
    // Arrange.
    const turn = create(conversationv1.TurnIdSchema, { value: "turn-9" });
    const { gate, written } = gateWith(undefined, (agentId) => (agentId.value === AGENT.value ? turn : undefined));

    // Act.
    void gate.canUseTool("Bash", { command: "ls" }, callOptions());
    await Promise.resolve();

    // Assert.
    expect(written[0]?.turn?.value).toBe("turn-9");
  });

  it("leaves an ask unstamped when the session names no turn for its book", async () => {
    // Arrange.
    const { gate, written } = gateWith();

    // Act.
    void gate.canUseTool("Bash", { command: "ls" }, callOptions());
    await Promise.resolve();

    // Assert.
    expect(written[0]?.turn).toBeUndefined();
  });

  it("leaves a main-agent ask on the main agent's book", async () => {
    // Arrange.
    const { gate, written } = gateWith();

    // Act.
    void gate.canUseTool("Bash", { command: "ls" }, callOptions());
    await Promise.resolve();

    // Assert.
    expect(written[0]?.agentId?.value).toBe(AGENT.value);
  });

  it("lands an ask under an UNKNOWN agent on the main agent rather than dropping it", async () => {
    // The vendor is blocked on this callback; an ask nobody can see never
    // resolves and wedges the process.
    const { gate, written } = gateWith();

    // Act.
    void gate.canUseTool("Bash", { command: "ls" }, callOptions({ agentID: "agent-nobody" }));
    await Promise.resolve();

    // Assert.
    expect(written[0]?.agentId?.value).toBe(AGENT.value);
  });
});

/**
 * An ask whose book the session must ASK THE STORE for (a subagent whose spawn
 * this process never saw): `agentFor` answers a promise, and the gate opens the
 * ask once it settles.
 */
describe("an ask whose book is resolved asynchronously", () => {
  /** A gate whose `agentFor` answers through a promise the test settles. */
  function deferredGate(): {
    gate: PermissionGate;
    written: PersistEntry[];
    settle: (agent: conversationv1.AgentId | undefined) => void;
  } {
    const written: PersistEntry[] = [];
    let settle: (agent: conversationv1.AgentId | undefined) => void = () => undefined;
    const answer = new Promise<conversationv1.AgentId | undefined>((resolve) => {
      settle = resolve;
    });
    const gate = new PermissionGate({
      mainAgentId: () => AGENT,
      agentFor: () => answer,
      persist: (entries) => written.push(...entries),
      keepalive: () => false,
      turn: () => undefined,
      nowMs: () => 1000,
      onPermissionModeSet: () => undefined,
      onAskOpened: () => undefined,
      unattended: () => false,
      remoteControl: () => false,
    });
    return { gate, written, settle: (agent) => settle(agent) };
  }

  it("writes the ask on the book the lookup named", async () => {
    // Arrange.
    const { gate, written, settle } = deferredGate();
    void gate.canUseTool("Bash", { command: "ls" }, callOptions({ agentID: "a5583" }));

    // Act.
    settle(SUBAGENT);
    await Promise.resolve();
    await Promise.resolve();

    // Assert.
    expect(written[0]?.agentId?.value).toBe(SUBAGENT.value);
  });

  it("writes the ask on the main agent when the lookup named none", async () => {
    // Arrange.
    const { gate, written, settle } = deferredGate();
    void gate.canUseTool("Bash", { command: "ls" }, callOptions({ agentID: "a5583" }));

    // Act.
    settle(undefined);
    await Promise.resolve();
    await Promise.resolve();

    // Assert.
    expect(written[0]?.agentId?.value).toBe(AGENT.value);
  });

  it("denies an ask whose lookup spanned a stand-down, so the vendor is never left blocked", async () => {
    // Arrange.
    const { gate, settle } = deferredGate();
    const pending = gate.canUseTool("Bash", { command: "ls" }, callOptions({ agentID: "a5583" }));
    gate.standDown("the main agent was stopped", "denied");

    // Act.
    settle(SUBAGENT);
    const result = await pending;

    // Assert.
    expect(result).toEqual({ behavior: "deny", message: "the main agent was stopped" });
  });

  it("leaves no ask registered after a stand-down the lookup spanned", async () => {
    // Arrange.
    const { gate, settle } = deferredGate();
    const pending = gate.canUseTool("Bash", { command: "ls" }, callOptions({ agentID: "a5583" }));
    gate.standDown("the main agent was stopped", "denied");

    // Act.
    settle(SUBAGENT);
    await pending;

    // Assert.
    expect(gate.pendingCount).toBe(0);
  });

  it("registers nothing until the lookup settles", () => {
    // Arrange.
    const { gate } = deferredGate();

    // Act.
    void gate.canUseTool("Bash", { command: "ls" }, callOptions({ agentID: "a5583" }));

    // Assert.
    expect(gate.pendingCount).toBe(0);
  });
});

/**
 * The refusal arms and the unlanded oneof paths.
 *
 * Every case below is a REFUSAL or a shape the happy-path scenarios never
 * produce: a vocabulary word the vendor added that this build has no spelling
 * for, an echo that is not the offer, a decision with no arm. Each one asserts
 * the observable outcome — the thrown message, the returned outcome word, or
 * the exact field written — rather than merely reaching the line.
 */
describe("the standing token, on words this build does not know", () => {
  it("marks a destination this build has no spelling for UNSPECIFIED rather than guessing one", () => {
    // Arrange: a destination word from a vendor newer than this build.
    const suggestion = {
      type: "addRules",
      destination: "enterpriseSettings",
      behavior: "allow",
      rules: [{ toolName: "Bash" }],
    } as unknown as PermissionUpdateLike;

    // Act.
    const standing = toStanding([suggestion]);

    // Assert.
    expect(standing.changes[0]?.destination).toBe(conversationv1.AgentPermissionDestination.UNSPECIFIED);
  });

  it("marks a behavior this build has no spelling for UNSPECIFIED rather than guessing one", () => {
    // Arrange.
    const suggestion = {
      type: "addRules",
      destination: "session",
      behavior: "confirm",
      rules: [{ toolName: "Bash" }],
    } as unknown as PermissionUpdateLike;

    // Act.
    const change = toStanding([suggestion]).changes[0]?.change;

    // Assert.
    expect(change?.case === "addRules" ? change.value.behavior : undefined).toBe(
      conversationv1.AgentPermissionBehavior.UNSPECIFIED,
    );
  });

  it("round-trips replaced rules", () => {
    const update: PermissionUpdateLike[] = [
      { type: "replaceRules", destination: "projectSettings", behavior: "deny", rules: [{ toolName: "Write" }] },
    ];

    expect(fromStanding(toStanding(update))).toEqual(update);
  });

  it("round-trips removed rules", () => {
    const update: PermissionUpdateLike[] = [
      { type: "removeRules", destination: "cliArg", behavior: "ask", rules: [{ toolName: "Read" }] },
    ];

    expect(fromStanding(toStanding(update))).toEqual(update);
  });

  it("round-trips removed directories", () => {
    const update: PermissionUpdateLike[] = [
      { type: "removeDirectories", destination: "userSettings", directories: ["/tmp/y"] },
    ];

    expect(fromStanding(toStanding(update))).toEqual(update);
  });
});

describe("reading an echoed standing token back", () => {
  it("refuses a destination with no vendor spelling rather than picking one", () => {
    // Arrange: UNSPECIFIED is exactly what toStanding writes for an unknown word.
    const standing = create(conversationv1.AgentPermissionStandingSchema, {
      changes: [
        create(conversationv1.AgentPermissionChangeSchema, {
          destination: conversationv1.AgentPermissionDestination.UNSPECIFIED,
          change: {
            case: "addRules",
            value: create(conversationv1.AgentPermissionRulesAddedSchema, {}),
          },
        }),
      ],
    });

    // Act + Assert.
    expect(() => fromStanding(standing)).toThrow(/has no vendor spelling/);
  });

  it("falls back to ask for a behavior with no vendor spelling, the most restrictive of the three", () => {
    const standing = create(conversationv1.AgentPermissionStandingSchema, {
      changes: [
        create(conversationv1.AgentPermissionChangeSchema, {
          destination: conversationv1.AgentPermissionDestination.SESSION,
          change: {
            case: "addRules",
            value: create(conversationv1.AgentPermissionRulesAddedSchema, {
              behavior: conversationv1.AgentPermissionBehavior.UNSPECIFIED,
            }),
          },
        }),
      ],
    });

    expect(fromStanding(standing)[0]?.type === "addRules" ? fromStanding(standing)[0] : undefined).toMatchObject({
      behavior: "ask",
    });
  });

  it("refuses a set_mode change that carries no mode", () => {
    const standing = create(conversationv1.AgentPermissionStandingSchema, {
      changes: [
        create(conversationv1.AgentPermissionChangeSchema, {
          destination: conversationv1.AgentPermissionDestination.SESSION,
          change: { case: "setMode", value: create(conversationv1.AgentPermissionModeSetSchema, {}) },
        }),
      ],
    });

    expect(() => fromStanding(standing)).toThrow(/carries no mode/);
  });

  it("refuses a change with no arm at all", () => {
    const standing = create(conversationv1.AgentPermissionStandingSchema, {
      changes: [
        create(conversationv1.AgentPermissionChangeSchema, {
          destination: conversationv1.AgentPermissionDestination.SESSION,
        }),
      ],
    });

    expect(() => fromStanding(standing)).toThrow(/carries no arm/);
  });
});

describe("the question batch, on inputs that do not have the shape", () => {
  it("refuses a question with no header rather than asking a question nobody asked", () => {
    expect(() => toQuestionBatch({ questions: [{ question: "why?" }] })).toThrow(
      /no question text or header/,
    );
  });

  it("refuses an option with no description", () => {
    const input = {
      questions: [{ question: "why?", header: "Why", options: [{ label: "because" }] }],
    };

    expect(() => toQuestionBatch(input)).toThrow(/no label or description/);
  });

  it("carries an option's preview when the vendor stated one", () => {
    const input = {
      questions: [
        {
          question: "why?",
          header: "Why",
          options: [{ label: "because", description: "d", preview: "a diff" }],
        },
      ],
    };

    const choices = toQuestionBatch(input).questions[0]?.choices;

    expect(choices?.case === "singleSelect" ? choices.value.options[0]?.preview : undefined).toBe("a diff");
  });

  it("treats a question with no options array as a question with no options", () => {
    const choices = toQuestionBatch({ questions: [{ question: "why?", header: "Why" }] }).questions[0]?.choices;

    expect(choices?.case === "singleSelect" ? choices.value.options.length : undefined).toBe(0);
  });
});

describe("serializing an answer that names nothing", () => {
  it("refuses an answer whose question carries no text", () => {
    const empty = create(conversationv1.AgentQuestionAnswersSchema, {
      answers: [create(conversationv1.AgentQuestionSelectionSchema, {})],
    });

    expect(() => toVendorAnswers(empty)).toThrow(/names no question/);
  });

  it("serializes a chosen option that carries no label as the empty string", () => {
    const unlabelled = create(conversationv1.AgentQuestionAnswersSchema, {
      answers: [
        create(conversationv1.AgentQuestionSelectionSchema, {
          question: create(conversationv1.AgentQuestionTextSchema, { text: "q" }),
          chosen: [create(conversationv1.AgentQuestionChoiceSchema, {})],
        }),
      ],
    });

    expect(toVendorAnswers(unlabelled)).toEqual({ q: "" });
  });
});

describe("validating an echo, on the shapes the happy path never produces", () => {
  it("accepts two labels on a MULTI-select, which is what multi-select means", () => {
    const batch = toQuestionBatch({ questions: [{ ...QUESTION_INPUT.questions[0], multiSelect: true }] });

    expect(validateAnswers(batch, answers(["Pepperoni", "Margherita"]))).toBeUndefined();
  });

  it("refuses an answer whose question carries no text, reporting the empty text", () => {
    const batch = toQuestionBatch(QUESTION_INPUT);
    const nameless = create(conversationv1.AgentQuestionAnswersSchema, {
      answers: [create(conversationv1.AgentQuestionSelectionSchema, {})],
    });

    expect(validateAnswers(batch, nameless)).toBe('no question with the text "" is open');
  });

  it("refuses every label against a question whose choices arm is unset, because it offers none", () => {
    // Arrange: a batch built by hand — the vendor's own inputs always set an arm.
    const batch = create(conversationv1.AgentQuestionBatchSchema, {
      questions: [
        create(conversationv1.AgentQuestionAskedSchema, {
          question: create(conversationv1.AgentQuestionTextSchema, { text: "q" }),
          header: "Q",
        }),
      ],
    });
    const answer = create(conversationv1.AgentQuestionAnswersSchema, {
      answers: [
        create(conversationv1.AgentQuestionSelectionSchema, {
          question: create(conversationv1.AgentQuestionTextSchema, { text: "q" }),
          chosen: [
            create(conversationv1.AgentQuestionChoiceSchema, {
              label: create(conversationv1.AgentQuestionOptionLabelSchema, { label: "anything" }),
            }),
          ],
        }),
      ],
    });

    expect(validateAnswers(batch, answer)).toBe('"anything" is not an option of "q"');
  });

  it("treats a chosen choice with no label as the empty label, which no option offers", () => {
    const batch = toQuestionBatch(QUESTION_INPUT);
    const answer = create(conversationv1.AgentQuestionAnswersSchema, {
      answers: [
        create(conversationv1.AgentQuestionSelectionSchema, {
          question: create(conversationv1.AgentQuestionTextSchema, {
            text: "What type of pizza do you want?",
          }),
          chosen: [create(conversationv1.AgentQuestionChoiceSchema, {})],
        }),
      ],
    });

    expect(validateAnswers(batch, answer)).toBe(
      '"" is not an option of "What type of pizza do you want?"',
    );
  });

  it("treats an OPTION with no label as offering the empty label, so an empty choice matches it", () => {
    const batch = create(conversationv1.AgentQuestionBatchSchema, {
      questions: [
        create(conversationv1.AgentQuestionAskedSchema, {
          question: create(conversationv1.AgentQuestionTextSchema, { text: "q" }),
          header: "Q",
          choices: {
            case: "singleSelect",
            value: create(conversationv1.AgentQuestionSingleSelectSchema, {
              options: [create(conversationv1.AgentQuestionOptionSchema, {})],
            }),
          },
        }),
      ],
    });
    const answer = create(conversationv1.AgentQuestionAnswersSchema, {
      answers: [
        create(conversationv1.AgentQuestionSelectionSchema, {
          question: create(conversationv1.AgentQuestionTextSchema, { text: "q" }),
          chosen: [create(conversationv1.AgentQuestionChoiceSchema, {})],
        }),
      ],
    });

    expect(validateAnswers(batch, answer)).toBeUndefined();
  });
});

describe("the bound on the denial memory", () => {
  it("forgets the oldest denial once the bound is passed, so it never becomes a second history", () => {
    // Arrange: the bound is 256; note one more than that.
    const { gate } = gateWith();

    // Act.
    for (let index = 0; index <= 256; index += 1) gate.noteVendorDenial(`toolu_${index}`);

    // Assert.
    expect([gate.deniedCall("toolu_0"), gate.deniedCall("toolu_1"), gate.deniedCall("toolu_256")]).toEqual([
      false,
      true,
      true,
    ]);
  });
});

describe("a permission decision the gate cannot apply", () => {
  it("reports no_open_ask for a decision that names no ask at all", () => {
    const { gate } = gateWith();

    expect(
      gate.decidePermission(create(conversationv1.AgentPermissionDecisionSchema, {})),
    ).toBe("no_open_ask");
  });

  it("REFUSES a standing allow that carries no standing", async () => {
    // Arrange.
    const { gate } = gateWith();
    void gate.canUseTool(
      "Bash",
      {},
      callOptions({ suggestions: [{ type: "addRules", destination: "session", behavior: "allow", rules: [{ toolName: "Bash" }] }] }),
    );
    await Promise.resolve();

    // Act.
    const outcome = gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: {
          case: "allowed",
          value: create(conversationv1.AgentPermissionAllowedSchema, {
            scope: {
              case: "standing",
              value: create(conversationv1.AgentPermissionAllowedStandingSchema, {}),
            },
          }),
        },
      }),
    );

    // Assert: the ask is still open, so the vendor is still blocked on a real answer.
    expect([outcome, gate.pendingCount]).toEqual(["answer_mismatch", 1]);
  });

  it("REFUSES a decision with no arm rather than inventing one", async () => {
    const { gate } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    const outcome = gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
      }),
    );

    expect([outcome, gate.pendingCount]).toEqual(["answer_mismatch", 1]);
  });
});

describe("the trigger facts, one arm at a time", () => {
  async function triggerOf(overrides: Record<string, unknown>): Promise<conversationv1.AgentPermissionTrigger | undefined> {
    const { gate, written } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions(overrides));
    await Promise.resolve();
    const item = written[0]?.item;
    const update =
      item?.kind === "frame" && item.frame.result.case === "update" ? item.frame.result.value.update : undefined;
    return update?.case === "permission" && update.value.result.case === "start"
      ? update.value.result.value.trigger
      : undefined;
  }

  it("states the matched ask rule and its content when the vendor named one", async () => {
    const trigger = await triggerOf({
      matchedAskRule: { source: "projectSettings", toolName: "Bash", ruleContent: "git push" },
    });

    expect([trigger?.askRule?.source, trigger?.askRule?.toolName, trigger?.askRule?.ruleContent]).toEqual([
      "projectSettings",
      "Bash",
      "git push",
    ]);
  });

  it("leaves the rule content unset when the matched rule named none", async () => {
    const trigger = await triggerOf({ matchedAskRule: { source: "cliArg", toolName: "Bash" } });

    expect(trigger?.askRule?.ruleContent).toBeUndefined();
  });

  it("states the vendor's decision reason as the trigger note", async () => {
    const trigger = await triggerOf({ decisionReason: "the classifier could not decide" });

    expect([trigger?.note?.text, trigger?.blockedPath, trigger?.askRule]).toEqual([
      "the classifier could not decide",
      undefined,
      undefined,
    ]);
  });
});

/**
 * The unknown-word fallbacks, on the two rule arms the round-trip tests reach
 * only with words this build already knows. A vendor newer than this build
 * spells a behavior we have never seen, and each arm must degrade the same way:
 * UNSPECIFIED going out, `ask` coming back — never a guessed grant.
 */
describe("rule replacement and removal, on behavior words this build does not know", () => {
  const unknownBehavior = (type: "replaceRules" | "removeRules"): PermissionUpdateLike =>
    ({
      type,
      destination: "session",
      behavior: "confirm",
      rules: [{ toolName: "Bash" }],
    }) as unknown as PermissionUpdateLike;

  const echoed = (
    type: "replaceRules" | "removeRules",
  ): conversationv1.AgentPermissionStanding =>
    create(conversationv1.AgentPermissionStandingSchema, {
      changes: [
        create(conversationv1.AgentPermissionChangeSchema, {
          destination: conversationv1.AgentPermissionDestination.SESSION,
          change:
            type === "replaceRules"
              ? {
                  case: "replaceRules",
                  value: create(conversationv1.AgentPermissionRulesReplacedSchema, {
                    behavior: conversationv1.AgentPermissionBehavior.UNSPECIFIED,
                  }),
                }
              : {
                  case: "removeRules",
                  value: create(conversationv1.AgentPermissionRulesRemovedSchema, {
                    behavior: conversationv1.AgentPermissionBehavior.UNSPECIFIED,
                  }),
                },
        }),
      ],
    });

  it("marks a replacement's unknown behavior UNSPECIFIED rather than guessing one", () => {
    const change = toStanding([unknownBehavior("replaceRules")]).changes[0]?.change;

    expect(change?.case === "replaceRules" ? change.value.behavior : undefined).toBe(
      conversationv1.AgentPermissionBehavior.UNSPECIFIED,
    );
  });

  it("marks a removal's unknown behavior UNSPECIFIED rather than guessing one", () => {
    const change = toStanding([unknownBehavior("removeRules")]).changes[0]?.change;

    expect(change?.case === "removeRules" ? change.value.behavior : undefined).toBe(
      conversationv1.AgentPermissionBehavior.UNSPECIFIED,
    );
  });

  it("reads an unspecified replacement behavior back as ask, the most restrictive of the three", () => {
    expect(fromStanding(echoed("replaceRules"))[0]).toMatchObject({
      type: "replaceRules",
      behavior: "ask",
    });
  });

  it("reads an unspecified removal behavior back as ask, the most restrictive of the three", () => {
    expect(fromStanding(echoed("removeRules"))[0]).toMatchObject({
      type: "removeRules",
      behavior: "ask",
    });
  });
});

describe("the asks a re-announcement states", () => {
  it("lists an open question as its start frame carried it", async () => {
    // Arrange
    const { gate } = gateWith();
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();

    // Act
    const asks = gate.openAsks();

    // Assert
    const ask = asks[0]?.ask;
    expect({
      count: asks.length,
      agent: asks[0]?.agent?.value,
      id: ask?.case === "question" ? ask.value.id?.value : undefined,
      open: ask?.case === "question" ? ask.value.result.case : undefined,
    }).toEqual({ count: 1, agent: "agent-1", id: "toolu_1", open: "start" });
  });

  it("lists an open permission as its start frame carried it", async () => {
    // Arrange
    const { gate } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions({ title: "Run a command", displayName: "Bash" }));
    await Promise.resolve();

    // Act
    const ask = gate.openAsks()[0]?.ask;

    // Assert
    const start = ask?.case === "permission" && ask.value.result.case === "start" ? ask.value.result.value : undefined;
    expect(start?.prompt?.title).toBe("Run a command");
  });

  it("lists the asks in the order they opened", async () => {
    // Arrange
    const { gate } = gateWith();
    void gate.canUseTool("Bash", {}, callOptions({ toolUseID: "toolu_a" }));
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions({ toolUseID: "toolu_b" }));
    await Promise.resolve();

    // Act
    const order = gate.openAsks().map((open) => open.ask.case);

    // Assert
    expect(order).toEqual(["permission", "question"]);
  });

  it("leaves out an ask once it is answered", async () => {
    // Arrange
    const { gate } = gateWith();
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();

    // Act
    gate.answerQuestion(create(conversationv1.AgentQuestionIdSchema, { value: "toolu_1" }), answers(["Pepperoni"]));

    // Assert
    expect(gate.openAsks()).toEqual([]);
  });

  it("leaves out an ask a keep-alive raised", async () => {
    // Arrange
    const { gate } = gateWith(() => true);
    void gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();

    // Act
    const asks = gate.openAsks();

    // Assert
    expect(asks).toEqual([]);
  });
});

/** A clock reading each of READINGS in turn, then holding the last. */
function clock(...readings: number[]): () => number {
  let next = 0;
  return () => readings[Math.min(next++, readings.length - 1)] ?? 0;
}

/** The settle instant on the SECOND frame written: an ask's success frame. */
function settledAtOf(written: PersistEntry[]): { atMs: bigint; startedAtMs: bigint | undefined } | undefined {
  const item = written[1]?.item;
  if (item?.kind !== "frame" || item.frame.result.case !== "update") return undefined;
  const update = item.frame.result.value.update;
  const settled =
    update.case === "question" && update.value.result.case === "success"
      ? update.value.result.value.settledAt
      : update.case === "permission" && update.value.result.case === "success"
        ? update.value.result.value.settledAt
        : undefined;
  return settled === undefined ? undefined : { atMs: settled.atMs, startedAtMs: settled.startedAt?.atMs };
}

describe("the settle instant an ask states", () => {
  it("stamps an answered question's settle with the ask's start restated", async () => {
    // Arrange — posed at 1000, answered at 4000.
    const { gate, written } = gateWith(undefined, undefined, clock(1000, 4000));
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();
    // Act
    gate.answerQuestion(create(conversationv1.AgentQuestionIdSchema, { value: "toolu_1" }), answers(["Pepperoni"]));
    // Assert
    expect(settledAtOf(written)).toEqual({ atMs: 4000n, startedAtMs: 1000n });
  });

  it("stamps a stood-down question's settle with the ask's start restated", async () => {
    // Arrange
    const { gate, written } = gateWith(undefined, undefined, clock(1000, 7000));
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();
    // Act
    gate.standDown("the session was killed", "abandoned");
    // Assert
    expect(settledAtOf(written)).toEqual({ atMs: 7000n, startedAtMs: 1000n });
  });

  it("stamps a decided permission's settle with the ask's start restated", async () => {
    // Arrange
    const { gate, written } = gateWith(undefined, undefined, clock(1000, 2500));
    void gate.canUseTool("Bash", {}, callOptions());
    await Promise.resolve();
    // Act
    gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: {
          case: "allowed",
          value: create(conversationv1.AgentPermissionAllowedSchema, {
            scope: { case: "once", value: create(conversationv1.AgentPermissionAllowedOnceSchema, {}) },
          }),
        },
      }),
    );
    // Assert
    expect(settledAtOf(written)).toEqual({ atMs: 2500n, startedAtMs: 1000n });
  });
});

describe("the session hears every ask that blocks the vendor", () => {
  it("tells the session a question opened before its start frame is recorded", () => {
    // Arrange
    const { gate, asksOpened } = gateWith();

    // Act
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, { signal: new AbortController().signal, toolUseID: "toolu_q", requestId: "r" });

    // Assert
    expect(asksOpened).toEqual([0]);
  });

  it("tells the session a permission ask opened before its start frame is recorded", () => {
    // Arrange
    const { gate, asksOpened } = gateWith();

    // Act
    void gate.canUseTool("Bash", {}, { signal: new AbortController().signal, toolUseID: "toolu_p", requestId: "r" });

    // Assert
    expect(asksOpened).toEqual([0]);
  });

  it("tells the session nothing of an ask the keep-alive raised", () => {
    // Arrange
    const { gate, asksOpened } = gateWith(() => true);

    // Act
    void gate.canUseTool("Bash", {}, { signal: new AbortController().signal, toolUseID: "toolu_p", requestId: "r" });

    // Assert
    expect(asksOpened).toEqual([]);
  });

  it("reads an ask open while one blocks the vendor", () => {
    // Arrange
    const { gate } = gateWith();

    // Act
    void gate.canUseTool("Bash", {}, { signal: new AbortController().signal, toolUseID: "toolu_p", requestId: "r" });

    // Assert
    expect(gate.askOpen).toBe(true);
  });

  it("reads no ask open while only the keep-alive's ask stands", () => {
    // Arrange
    const { gate } = gateWith(() => true);

    // Act
    void gate.canUseTool("Bash", {}, { signal: new AbortController().signal, toolUseID: "toolu_p", requestId: "r" });

    // Assert
    expect(gate.askOpen).toBe(false);
  });

  it("reads no ask open once the gate stood every ask down", () => {
    // Arrange
    const { gate } = gateWith();
    void gate.canUseTool("Bash", {}, { signal: new AbortController().signal, toolUseID: "toolu_p", requestId: "r" });

    // Act
    gate.standDown("SIGTERM", "abandoned");

    // Assert
    expect(gate.askOpen).toBe(false);
  });
});

describe("an ask in an unattended merge remediation turn", () => {
  const OPTIONS = { signal: new AbortController().signal, toolUseID: "toolu_unattended", requestId: "req-1" };

  it.each([
    ["a question", ASK_USER_QUESTION_TOOL, QUESTION_INPUT],
    ["a permission ask", "Bash", { command: "ls" }],
  ])("denies %s at once, opening nothing", async (_name, tool, input) => {
    // Arrange
    const { gate, written, asksOpened } = gateWith(undefined, undefined, undefined, () => true);

    // Act
    const answer = await gate.canUseTool(tool, input, OPTIONS);

    // Assert
    expect([answer, written.length, asksOpened.length, gate.askOpen, gate.deniedCall("toolu_unattended")]).toEqual([
      { behavior: "deny", message: UNATTENDED_DENIAL },
      0,
      0,
      false,
      true,
    ]);
  });

  it("opens the ask as ever in an attended turn", async () => {
    // Arrange
    const { gate, asksOpened } = gateWith(undefined, undefined, undefined, () => false);

    // Act
    void gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, OPTIONS);
    await Promise.resolve();

    // Assert
    expect([gate.askOpen, asksOpened.length]).toEqual([true, 1]);
  });
});

/**
 * AN ASK THE VENDOR WITHDRAWS (the file comment's rule). With Remote Control
 * on, the vendor withdraws an ask claude.ai answered, and one its turn was
 * interrupted under, the same way: the abort of the signal it handed
 * `canUseTool`. The gate tells the two apart by the vendor's next word, and
 * never reports an interrupt as an answer from claude.ai.
 */
describe("an ask the vendor withdraws", () => {
  /** A gate with Remote Control on, or off. */
  const gate = (remoteControl: boolean) =>
    gateWith(undefined, undefined, undefined, undefined, () => remoteControl);

  /** Open a permission on `toolUseID` and withdraw it, as a `control_cancel_request` does. */
  async function withdrawn(
    opened: ReturnType<typeof gateWith>,
    options: Record<string, unknown> = {},
  ): Promise<{ answer: Promise<PermissionResultLike>; withdraw: () => void }> {
    const controller = new AbortController();
    const answer = opened.gate.canUseTool("Bash", { command: "git push" }, callOptions({ signal: controller.signal, ...options }));
    await Promise.resolve();
    return { answer, withdraw: () => controller.abort() };
  }

  /** How the latest permission row settled: the decision's arm, or "open". */
  const settledAs = (written: PersistEntry[]): string => {
    const item = written.at(-1)?.item;
    const update = item?.kind === "frame" && item.frame.result.case === "update" ? item.frame.result.value.update : undefined;
    if (update?.case !== "permission") return "none";
    return update.value.result.case === "success" ? (update.value.result.value.decision.case ?? "unset") : "open";
  };

  const result = (terminalReason?: string): SdkMessage =>
    ({ type: "result", subtype: terminalReason === undefined ? "success" : "error_during_execution", terminal_reason: terminalReason, uuid: "r", session_id: "s" }) as unknown as SdkMessage;
  const assistant = (parent: string | null): SdkMessage =>
    ({ type: "assistant", parent_tool_use_id: parent, uuid: "a", session_id: "s", message: { role: "assistant", content: [] } }) as unknown as SdkMessage;
  const toolResult = (toolUseId: string, isError: boolean): SdkMessage =>
    ({
      type: "user",
      parent_tool_use_id: null,
      uuid: "u",
      session_id: "s",
      message: { role: "user", content: [{ type: "tool_result", tool_use_id: toolUseId, content: "x", is_error: isError }] },
    }) as unknown as SdkMessage;
  const progress = (toolUseId: string): SdkMessage =>
    ({ type: "tool_progress", tool_use_id: toolUseId, tool_name: "Bash", parent_tool_use_id: null, elapsed_time_seconds: 1, uuid: "p", session_id: "s" }) as unknown as SdkMessage;

  it("leaves the ask open when Remote Control is off", async () => {
    // Arrange
    const opened = gate(false);
    const { withdraw } = await withdrawn(opened);

    // Act
    withdraw();

    // Assert
    expect([opened.gate.pendingAsk("toolu_1"), settledAs(opened.written)]).toEqual([{ kind: "permission" }, "open"]);
  });

  it("takes the ask out of the asks this host can answer when Remote Control is on", async () => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);

    // Act
    withdraw();

    // Assert
    expect([opened.gate.pendingAsk("toolu_1"), opened.gate.askOpen, opened.gate.openAsks()]).toEqual([undefined, false, []]);
  });

  it("releases the vendor's callback when it withdraws the ask", async () => {
    // Arrange
    const opened = gate(true);
    const { answer, withdraw } = await withdrawn(opened);

    // Act
    withdraw();

    // Assert
    expect((await answer).behavior).toBe("deny");
  });

  it("records no settlement until the vendor's next word says how the ask ended", async () => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);

    // Act
    withdraw();

    // Assert
    expect(settledAs(opened.written)).toBe("open");
  });

  it("withdraws at once an ask whose signal was already aborted when it was posed", async () => {
    // Arrange
    const opened = gate(true);
    const controller = new AbortController();
    controller.abort();

    // Act
    const answer = opened.gate.canUseTool("Bash", {}, callOptions({ signal: controller.signal }));

    // Assert
    expect([(await answer).behavior, opened.gate.pendingAsk("toolu_1")]).toEqual(["deny", undefined]);
  });

  it.each([
    { name: "the gated call's progress", message: progress("toolu_1") },
    { name: "the gated call's result that is no error", message: toolResult("toolu_1", false) },
    { name: "the main agent speaking again", message: assistant(null) },
    { name: "its turn ending other than by a user stop", message: result() },
  ])("settles a withdrawn ask as answered remotely on $name", async ({ message }) => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);
    withdraw();

    // Act
    opened.gate.noteVendorMessage(message);

    // Assert
    expect(settledAs(opened.written)).toBe("answeredRemotely");
  });

  it.each([
    { name: "a streaming abort", reason: "aborted_streaming" },
    { name: "a tools abort", reason: "aborted_tools" },
  ])("settles a withdrawn ask as the interrupt's denial when its turn ends by $name", async ({ reason }) => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);
    withdraw();

    // Act
    opened.gate.noteVendorMessage(result(reason));

    // Assert
    expect(settledAs(opened.written)).toBe("denied");
  });

  it.each([
    { name: "the gated call's error result (an interrupt's cancel)", message: toolResult("toolu_1", true) },
    { name: "another call's progress", message: progress("toolu_other") },
    { name: "another call's result", message: toolResult("toolu_other", false) },
    { name: "a subagent speaking", message: assistant("toolu_spawn") },
  ])("leaves a withdrawn ask unsettled on $name", async ({ message }) => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);
    withdraw();

    // Act
    opened.gate.noteVendorMessage(message);

    // Assert
    expect(settledAs(opened.written)).toBe("open");
  });

  it("settles a subagent's withdrawn ask when that subagent speaks again", async () => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened, { agentID: SUBAGENT.value });
    withdraw();

    // Act
    opened.gate.noteVendorMessage(assistant(SUBAGENT.value));

    // Assert
    expect(settledAs(opened.written)).toBe("answeredRemotely");
  });

  it("leaves a subagent's withdrawn ask unsettled when the main agent speaks", async () => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened, { agentID: SUBAGENT.value });
    withdraw();

    // Act
    opened.gate.noteVendorMessage(assistant(null));

    // Assert
    expect(settledAs(opened.written)).toBe("open");
  });

  it("settles a withdrawn ask once, whatever the vendor says after", async () => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);
    withdraw();
    opened.gate.noteVendorMessage(assistant(null));
    const rows = opened.written.length;

    // Act
    opened.gate.noteVendorMessage(result("aborted_streaming"));

    // Assert
    expect(opened.written.length).toBe(rows);
  });

  it("refuses a late local answer for a withdrawn ask as no open ask", async () => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);
    withdraw();

    // Act
    const outcome = opened.gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: { case: "allowed", value: create(conversationv1.AgentPermissionAllowedSchema, { scope: { case: "once", value: {} } }) },
      }),
    );

    // Assert
    expect([outcome, settledAs(opened.written)]).toEqual(["no_open_ask", "open"]);
  });

  it("ignores the abort of an ask answered here first", async () => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);
    opened.gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: "toolu_1" }),
        decision: { case: "allowed", value: create(conversationv1.AgentPermissionAllowedSchema, { scope: { case: "once", value: {} } }) },
      }),
    );
    const rows = opened.written.length;

    // Act
    withdraw();
    opened.gate.noteVendorMessage(assistant(null));

    // Assert
    expect([opened.written.length, settledAs(opened.written)]).toEqual([rows, "allowed"]);
  });

  it("never reports the shim's own interrupt as an answer: the stand-down settles the ask first", async () => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);
    opened.gate.standDown("turn t was killed", "denied");

    // Act: the vendor's cancel for the interrupt the shim just made.
    withdraw();
    opened.gate.noteVendorMessage(result());

    // Assert
    expect(settledAs(opened.written)).toBe("denied");
  });

  it("settles a withdrawn ask as abandoned when its query dies", async () => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);
    withdraw();

    // Act
    opened.gate.standDown("the vendor query died", "abandoned");

    // Assert
    expect(settledAs(opened.written)).toBe("abandoned");
  });

  it("settles every withdrawn ask as abandoned when the query is replaced", async () => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);
    withdraw();

    // Act
    const settled = opened.gate.settleWithdrawn("the vendor query was replaced", "abandoned");

    // Assert
    expect([settled, settledAs(opened.written)]).toEqual([1, "abandoned"]);
  });

  it("settles a withdrawn ask as denied on a stop", async () => {
    // Arrange
    const opened = gate(true);
    const { withdraw } = await withdrawn(opened);
    withdraw();

    // Act
    opened.gate.standDown("the main agent was stopped", "denied");

    // Assert
    expect(settledAs(opened.written)).toBe("denied");
  });

  it("settles a withdrawn question as answered on claude.ai when its turn goes on", async () => {
    // Arrange
    const opened = gate(true);
    const controller = new AbortController();
    void opened.gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions({ signal: controller.signal }));
    await Promise.resolve();
    controller.abort();

    // Act
    opened.gate.noteVendorMessage(assistant(null));

    // Assert
    const item = opened.written.at(-1)?.item;
    const update = item?.kind === "frame" && item.frame.result.case === "update" ? item.frame.result.value.update : undefined;
    expect(
      update?.case === "question" && update.value.result.case === "success" ? update.value.result.value.outcome.case : undefined,
    ).toBe("answeredRemotely");
  });
});

describe("asks carried between shims", () => {
  const decide = (gate: PermissionGate, ask = "toolu_1") =>
    gate.decidePermission(
      create(conversationv1.AgentPermissionDecisionSchema, {
        ask: create(conversationv1.AgentPermissionIdSchema, { value: ask }),
        decision: {
          case: "allowed",
          value: create(conversationv1.AgentPermissionAllowedSchema, {
            scope: { case: "once", value: create(conversationv1.AgentPermissionAllowedOnceSchema, {}) },
          }),
        },
      }),
    );

  /** A gate that took over one whose permission ask stands open; WITH states the new gate's. */
  async function carriedAsk(remoteControl = false): Promise<ReturnType<typeof gateWith>> {
    const last = gateWith();
    void last.gate.canUseTool("Bash", { command: "git push" }, callOptions());
    await Promise.resolve();
    const next = gateWith(undefined, undefined, undefined, undefined, () => remoteControl);
    next.gate.adopt(overTheWire(last.gate.carry()));
    return next;
  }

  it("stand open at once, and are not written again", async () => {
    const { gate, written } = await carriedAsk();
    expect(gate.pendingAsk("toolu_1")).toEqual({ kind: "permission" });
    expect(gate.askOpen).toBe(true);
    expect(written).toEqual([]);
  });

  it("go on where they stood when the vendor puts them again", async () => {
    const { gate, written } = await carriedAsk();
    const answer = gate.canUseTool("Bash", { command: "git push" }, callOptions());
    await Promise.resolve();
    expect(written).toEqual([]);
    decide(gate);
    expect(await answer).toEqual({ behavior: "allow" });
  });

  it("give the vendor an answer the user gave before it asked again", async () => {
    const { gate } = await carriedAsk();
    decide(gate);
    expect(await gate.canUseTool("Bash", { command: "git push" }, callOptions())).toEqual({ behavior: "allow" });
  });

  it("are none withdrawn when the vendor put every one again", async () => {
    const { gate } = await carriedAsk();
    void gate.canUseTool("Bash", { command: "git push" }, callOptions());
    expect(gate.rejoined("test")).toBe(0);
    expect(gate.pendingCount).toBe(1);
  });

  it("are withdrawn when the vendor no longer waits on them", async () => {
    const { gate } = await carriedAsk();
    const mark = logSinkMark();
    expect(gate.rejoined("test")).toBe(1);
    expect(gate.pendingCount).toBe(0);
    expect(logRecordsSince(mark).map((record) => record.message).join()).toContain("the vendor no longer waits on a carried ask");
  });

  it("are not withdrawn when the user answered them during the swap", async () => {
    const { gate } = await carriedAsk();
    decide(gate);
    const mark = logSinkMark();
    gate.rejoined("test");
    expect(logRecordsSince(mark)).toEqual([]);
  });

  it("are withdrawn by the signal of the call that put them again", async () => {
    const { gate } = await carriedAsk(true);
    const controller = new AbortController();
    void gate.canUseTool("Bash", { command: "git push" }, callOptions({ signal: controller.signal }));
    await Promise.resolve();
    controller.abort();
    expect(gate.pendingCount).toBe(0);
  });

  it("keep a question answerable with its own options", async () => {
    const last = gateWith();
    void last.gate.canUseTool(ASK_USER_QUESTION_TOOL, QUESTION_INPUT, callOptions());
    await Promise.resolve();
    const { gate } = gateWith();
    gate.adopt(overTheWire(last.gate.carry()));
    const question = create(conversationv1.AgentQuestionIdSchema, { value: "toolu_1" });
    expect(gate.answerQuestion(question, answers(["Anchovy"]))).toBe("answer_mismatch");
    expect(gate.answerQuestion(question, answers(["Pepperoni"]))).toBe("delivered");
  });

  it("carry an ask already withdrawn, still waiting to learn how it ended", async () => {
    const last = gateWith(undefined, undefined, undefined, undefined, () => true);
    const controller = new AbortController();
    void last.gate.canUseTool("Bash", { command: "git push" }, callOptions({ signal: controller.signal }));
    await Promise.resolve();
    controller.abort();
    const carried = overTheWire(last.gate.carry());
    const next = gateWith();
    next.gate.adopt(carried);
    expect(next.gate.pendingCount).toBe(0);
    expect(next.gate.carry()).toEqual(carried);
  });
});
