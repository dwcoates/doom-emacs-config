/**
 * The per-request base validators: that each accepts its legal request and
 * refuses the specific illegal shape it owns.
 */
import { create, type MessageInitShape } from "@bufbuild/protobuf";
import { Code, ConnectError } from "@connectrpc/connect";
import { describe, expect, it } from "vitest";
import { conversationv1, shimv1 } from "../../../src/proto.js";
import * as validate from "../../../src/service/validate/requests.js";
import * as requests from "../requests.js";
import { agentProfile } from "../requests.js";
import { logRecordsSince, logSinkMark } from "../../log-records.js";

function codeOf(act: () => void): Code | undefined {
  try {
    act();
    return undefined;
  } catch (err) {
    return ConnectError.from(err).code;
  }
}

describe("validateStartSessionRequest", () => {
  it("refuses a start that names no workspace", () => {
    // Arrange
    const request = requests.startSessionRequest();
    request.workspaceName = "";

    // Act, Assert
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("accepts a fresh start naming a model and a mode", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateStartSessionRequest(requests.startSessionRequest())),
    ).toBeUndefined();
  });

  it("accepts a resume naming a vendor session", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: agentProfile(),
      source: {
        case: "resume",
        value: create(shimv1.StartSessionResumeSchema, { vendorSessionId: "v-1" }),
      },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBeUndefined();
  });

  it("refuses a resume whose permission mode names no arm", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: agentProfile(),
      source: {
        case: "resume",
        value: create(shimv1.StartSessionResumeSchema, {
          vendorSessionId: "v-1",
          permissionMode: create(conversationv1.AgentPermissionModeSchema, {}),
        }),
      },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses a request with no session profile", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      source: { case: "resume", value: create(shimv1.StartSessionResumeSchema, { vendorSessionId: "v-1" }) },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses an agent profile that names no workspace standing", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: { kind: { case: "agent", value: {} } },
      source: { case: "resume", value: create(shimv1.StartSessionResumeSchema, { vendorSessionId: "v-1" }) },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("accepts an agent profile of its repository's lead", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      workspaceName: "main (doom)",
      profile: { kind: { case: "agent", value: { standing: { kind: { case: "lead", value: { space: { case: "repository", value: {} } } } }, landing: { landing: { case: "lead", value: {} } }, tools: {} } } },
      source: { case: "resume", value: create(shimv1.StartSessionResumeSchema, { vendorSessionId: "v-1" }) },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBeUndefined();
  });

  /** A resume under an agent profile with STANDING, LANDING and, when given, AUTOCOMPACTION. */
  function agentStart(
    standing: MessageInitShape<typeof shimv1.SessionProfileAgentStandingSchema>["kind"],
    landing: MessageInitShape<typeof shimv1.SessionProfileAgentLandingSchema>["landing"],
    autoCompaction?: MessageInitShape<typeof shimv1.SessionProfileAgentAutoCompactionSchema>["setting"],
  ): shimv1.StartSessionRequest {
    return create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: {
        kind: {
          case: "agent",
          value: {
            standing: { kind: standing },
            landing: { landing },
            tools: {},
            ...(autoCompaction === undefined ? {} : { autoCompaction: { setting: autoCompaction } }),
          },
        },
      },
      source: { case: "resume", value: create(shimv1.StartSessionResumeSchema, { vendorSessionId: "v-1" }) },
    });
  }

  it.each([
    { space: { case: "repository", value: {} } },
    { space: { case: "mergeQueue", value: {} } },
    { space: { case: "subsection", value: {} } },
    { space: { case: "oneShots", value: {} } },
  ] as const)("accepts a lead of the $space.case space on a lead's landing", ({ space }) => {
    // Arrange.
    const request = agentStart({ case: "lead", value: create(shimv1.SessionProfileAgentLeadSchema, { space }) }, { case: "lead", value: {} });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBeUndefined();
  });

  it("refuses a lead standing that names no space", () => {
    // Arrange.
    const request = agentStart({ case: "lead", value: create(shimv1.SessionProfileAgentLeadSchema, {}) }, { case: "lead", value: {} });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses a lead's landing beside a linked worktree's standing", () => {
    // Arrange.
    const request = agentStart({ case: "linkedWorkspace", value: {} }, { case: "lead", value: {} });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it.each([
    { setting: { case: "on", value: {} } },
    { setting: { case: "off", value: {} } },
  ] as const)("accepts an agent profile whose auto-compaction is $setting.case", ({ setting }) => {
    // Arrange.
    const request = agentStart({ case: "linkedWorkspace", value: {} }, { case: "throughQueue", value: {} }, setting);

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBeUndefined();
  });

  it("refuses an agent profile whose auto-compaction names no setting", () => {
    // Arrange.
    const request = agentStart({ case: "linkedWorkspace", value: {} }, { case: "throughQueue", value: {} }, { case: undefined });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses a chat profile with a blank system prompt", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      profile: { kind: { case: "chat", value: { systemPrompt: { text: "  " } } } },
      source: { case: "resume", value: create(shimv1.StartSessionResumeSchema, { vendorSessionId: "v-1" }) },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("accepts a chat profile with its system prompt", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      profile: { kind: { case: "chat", value: { systemPrompt: { text: "Answer questions." } } } },
      workspaceName: "why-sky",
      source: { case: "resume", value: create(shimv1.StartSessionResumeSchema, { vendorSessionId: "v-1" }) },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBeUndefined();
  });

  it("refuses a request that is neither fresh nor resume", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {});

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("accepts a resume naming its rolled-back turns", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: agentProfile(),
      source: {
        case: "resume",
        value: create(shimv1.StartSessionResumeSchema, {
          vendorSessionId: "v-1",
          rolledBackTurns: [create(conversationv1.TurnIdSchema, { value: "turn-1" })],
        }),
      },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBeUndefined();
  });

  it("refuses a rolled-back turn with an empty id", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: agentProfile(),
      source: {
        case: "resume",
        value: create(shimv1.StartSessionResumeSchema, {
          vendorSessionId: "v-1",
          rolledBackTurns: [create(conversationv1.TurnIdSchema, { value: "" })],
        }),
      },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses an agent profile that states no tools, naming the field", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: { kind: { case: "agent", value: { standing: { kind: { case: "linkedWorkspace", value: {} } }, landing: { landing: { case: "throughQueue", value: {} } } } } },
      source: {
        case: "resume",
        value: create(shimv1.StartSessionResumeSchema, { vendorSessionId: "v-1" }),
      },
    });

    // Act.
    let refusal: unknown;
    try {
      validate.validateStartSessionRequest(request);
    } catch (err) {
      refusal = err;
    }

    // Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
    expect(String(refusal)).toContain("profile.agent.tools is unset");
  });

  it("refuses a resume naming no vendor session", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: agentProfile(),
      source: {
        case: "resume",
        value: create(shimv1.StartSessionResumeSchema, { vendorSessionId: "" }),
      },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("accepts a fresh start naming NO model: the SDK's default takes effect", () => {
    // Optional since landing 7; SessionStarted.effective_model reports what
    // the SDK chose.
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: agentProfile(),
      source: {
        case: "fresh",
        value: create(shimv1.StartSessionFreshSchema, {
          permissionMode: requests.permissionMode(),
        }),
      },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBeUndefined();
  });

  it("still refuses a fresh start whose model is SET but named nothing", () => {
    // Saying nothing and meaning to say something are different requests.
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: agentProfile(),
      source: {
        case: "fresh",
        value: create(shimv1.StartSessionFreshSchema, {
          model: create(conversationv1.AgentModelSchema, { name: "" }),
          permissionMode: requests.permissionMode(),
        }),
      },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses a fresh start with an unset permission mode", () => {
    // Arrange.
    const request = create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: agentProfile(),
      source: {
        case: "fresh",
        value: create(shimv1.StartSessionFreshSchema, {
          model: create(conversationv1.AgentModelSchema, { name: "m" }),
        }),
      },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });
});

describe("validateWatchSessionRequest", () => {
  it("accepts the empty request the contract declares", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateWatchSessionRequest(requests.watchSessionRequest())),
    ).toBeUndefined();
  });
});

describe("validateSetSessionModelRequest", () => {
  it("accepts a request naming a model", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateSetSessionModelRequest(requests.setSessionModelRequest())),
    ).toBeUndefined();
  });

  it("refuses a request naming no model", () => {
    // Arrange.
    const request = create(shimv1.SetSessionModelRequestSchema, {});

    // Act, Assert.
    expect(codeOf(() => validate.validateSetSessionModelRequest(request))).toBe(
      Code.InvalidArgument,
    );
  });

  it("refuses a cold remediation with no arm set", () => {
    // Arrange.
    const request = create(shimv1.SetSessionModelRequestSchema, {
      model: create(conversationv1.AgentModelSchema, { name: "m" }),
      coldRemediation: create(conversationv1.SessionColdRemediationSchema, {}),
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateSetSessionModelRequest(request))).toBe(
      Code.InvalidArgument,
    );
  });
});

describe("validateSetSessionPermissionModeRequest", () => {
  it("refuses a request whose mode oneof is unset", () => {
    // Arrange.
    const request = create(shimv1.SetSessionPermissionModeRequestSchema, {
      permissionMode: create(conversationv1.AgentPermissionModeSchema, {}),
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateSetSessionPermissionModeRequest(request))).toBe(
      Code.InvalidArgument,
    );
  });
});

describe("validateSetSessionEffortRequest", () => {
  it("accepts a request naming a level", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateSetSessionEffortRequest(requests.setSessionEffortRequest())),
    ).toBeUndefined();
  });

  it("refuses a request naming no level", () => {
    // Arrange.
    const request = create(shimv1.SetSessionEffortRequestSchema, {});

    // Act, Assert.
    expect(codeOf(() => validate.validateSetSessionEffortRequest(request))).toBe(
      Code.InvalidArgument,
    );
  });
});

describe("validateSetSessionAutoCompactionRequest", () => {
  it("accepts a request naming a setting", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateSetSessionAutoCompactionRequest(requests.setSessionAutoCompactionRequest())),
    ).toBeUndefined();
  });

  it("refuses a request naming no setting", () => {
    // Arrange.
    const request = create(shimv1.SetSessionAutoCompactionRequestSchema, {});

    // Act, Assert.
    expect(codeOf(() => validate.validateSetSessionAutoCompactionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses a setting with no arm set", () => {
    // Arrange.
    const request = create(shimv1.SetSessionAutoCompactionRequestSchema, {
      autoCompaction: create(shimv1.SessionProfileAgentAutoCompactionSchema, {}),
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateSetSessionAutoCompactionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("records the refusal at the boundary that made it", () => {
    // Arrange.
    const request = create(shimv1.SetSessionAutoCompactionRequestSchema, {});
    const before = logSinkMark();

    // Act.
    codeOf(() => validate.validateSetSessionAutoCompactionRequest(request));

    // Assert.
    expect(logRecordsSince(before).some((record) => record.message === "refused a SetSessionAutoCompaction request that violates the validation invariant")).toBe(true);
  });
});

describe("validateSetSessionRemoteControlRequest", () => {
  const request = (fields: { enabled: boolean; name?: string; reattachBridgeSessionId?: string }) =>
    create(shimv1.SetSessionRemoteControlRequestSchema, fields);

  it("accepts an ON naming the session", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateSetSessionRemoteControlRequest(requests.setSessionRemoteControlRequest())),
    ).toBeUndefined();
  });

  it("accepts an ON re-binding a previous bridge session", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() =>
        validate.validateSetSessionRemoteControlRequest(
          request({ enabled: true, name: "parser-fix", reattachBridgeSessionId: "session_1" }),
        ),
      ),
    ).toBeUndefined();
  });

  it("refuses an ON naming no session", () => {
    // Arrange, Act, Assert.
    expect(codeOf(() => validate.validateSetSessionRemoteControlRequest(request({ enabled: true })))).toBe(
      Code.InvalidArgument,
    );
  });

  it("refuses an ON whose stated reattach id is empty", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() =>
        validate.validateSetSessionRemoteControlRequest(
          request({ enabled: true, name: "parser-fix", reattachBridgeSessionId: "" }),
        ),
      ),
    ).toBe(Code.InvalidArgument);
  });

  it("accepts an OFF naming nothing", () => {
    // Arrange, Act, Assert.
    expect(codeOf(() => validate.validateSetSessionRemoteControlRequest(request({ enabled: false })))).toBeUndefined();
  });

  it("ignores an OFF's empty reattach id, which the contract ignores", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateSetSessionRemoteControlRequest(request({ enabled: false, reattachBridgeSessionId: "" }))),
    ).toBeUndefined();
  });
});

describe("validateHibernateRequest", () => {
  it("accepts the empty request the contract declares", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateHibernateRequest(requests.hibernateRequest())),
    ).toBeUndefined();
  });
});

describe("validateSendKeepaliveRequest", () => {
  it("accepts the empty request the contract declares", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateSendKeepaliveRequest(requests.sendKeepaliveRequest())),
    ).toBeUndefined();
  });

  it("accepts a parked conversation with its profile", () => {
    // Arrange
    const request = create(shimv1.SendKeepaliveRequestSchema, {
      parked: { vendorSessionId: "parked-1", profile: agentProfile() },
    });

    // Act, Assert
    expect(codeOf(() => validate.validateSendKeepaliveRequest(request))).toBeUndefined();
  });

  it.each([
    { name: "no conversation", parked: () => ({ vendorSessionId: "", profile: agentProfile() }) },
    { name: "no profile", parked: () => ({ vendorSessionId: "parked-1" }) },
  ])("refuses a parked conversation with $name", ({ parked }) => {
    // Arrange
    const request = create(shimv1.SendKeepaliveRequestSchema, { parked: parked() });

    // Act, Assert
    expect(codeOf(() => validate.validateSendKeepaliveRequest(request))).toBe(Code.InvalidArgument);
  });
});

describe("validateRetryVendorErrorNowRequest", () => {
  it("accepts the empty request the contract declares", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateRetryVendorErrorNowRequest(requests.retryVendorErrorNowRequest())),
    ).toBeUndefined();
  });
});

describe("validateNetworkChangedRequest", () => {
  it("accepts the empty request the contract declares", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateNetworkChangedRequest(requests.networkChangedRequest())),
    ).toBeUndefined();
  });
});

describe("validateKillSessionRequest", () => {
  it("accepts force:false, which is a value and not an absence", () => {
    // Arrange.
    const request = create(shimv1.KillSessionRequestSchema, { force: false });

    // Act, Assert.
    expect(codeOf(() => validate.validateKillSessionRequest(request))).toBeUndefined();
  });
});

describe("validateDetachSessionRequest", () => {
  it.each([
    { name: "accepts a successor whose shape is named", request: requests.detachSessionRequest(), want: undefined },
    { name: "refuses one that names no successor", request: create(shimv1.DetachSessionRequestSchema, {}), want: Code.InvalidArgument },
    {
      name: "refuses a successor of an empty shape",
      request: create(shimv1.DetachSessionRequestSchema, { successor: create(shimv1.CarryShapeSchema, {}) }),
      want: Code.InvalidArgument,
    },
  ])("$name", ({ request, want }) => {
    // Act, Assert.
    expect(codeOf(() => validate.validateDetachSessionRequest(request))).toBe(want);
  });
});

describe("validateStartSessionRequest of an attach", () => {
  it.each([
    { name: "accepts one that names a carry", detached: create(shimv1.DetachedSessionSchema, { carryPath: "/state/one.carry" }), want: undefined },
    { name: "refuses one that names no detached session", detached: undefined, want: Code.InvalidArgument },
    { name: "refuses an empty carry path", detached: create(shimv1.DetachedSessionSchema, {}), want: Code.InvalidArgument },
  ])("$name", ({ detached, want }) => {
    // Arrange.
    const request = requests.startSessionRequest();
    request.source = { case: "attach", value: create(shimv1.StartSessionAttachSchema, detached === undefined ? {} : { detached }) };

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(want);
  });
});

describe("validateStartTurnRequest", () => {
  it("accepts a fully stated turn", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateStartTurnRequest(requests.startTurnRequest())),
    ).toBeUndefined();
  });

  it("refuses a turn with no id, which the shim never mints for itself", () => {
    // Arrange.
    const request = create(shimv1.StartTurnRequestSchema, {
      said: requests.said(),
      origin: conversationv1.PromptOrigin.USER_SENT,
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartTurnRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses a turn with an unstated origin", () => {
    // Arrange.
    const request = create(shimv1.StartTurnRequestSchema, {
      turn: create(conversationv1.TurnIdSchema, { value: "t" }),
      said: requests.said(),
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartTurnRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses a known_through pointer that is present but empty", () => {
    // Arrange.
    const request = create(shimv1.StartTurnRequestSchema, {
      turn: create(conversationv1.TurnIdSchema, { value: "t" }),
      said: requests.said(),
      origin: conversationv1.PromptOrigin.USER_SENT,
      opening: { case: "knownThrough", value: create(conversationv1.HistoryPointerSchema, { value: "" }) },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartTurnRequest(request))).toBe(Code.InvalidArgument);
  });
});

describe("validateStartTurnRequest sent_by", () => {
  it("refuses an agent's prompt that names no sender", () => {
    // Arrange.
    const request = create(shimv1.StartTurnRequestSchema, {
      turn: create(conversationv1.TurnIdSchema, { value: "t" }),
      said: requests.said(),
      origin: conversationv1.PromptOrigin.AGENT_SENT,
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartTurnRequest(request))).toBe(Code.InvalidArgument);
  });

  it("accepts an agent's prompt that names its sender", () => {
    // Arrange.
    const request = create(shimv1.StartTurnRequestSchema, {
      turn: create(conversationv1.TurnIdSchema, { value: "t" }),
      said: requests.said(),
      origin: conversationv1.PromptOrigin.AGENT_SENT,
      sentBy: create(shimv1.StartTurnSentBySchema, { workspaceId: "ws-sender", workspaceName: "parser-fix" }),
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartTurnRequest(request))).toBeUndefined();
  });
});

describe("validateStartTurnRequest tail_only", () => {
  it("accepts a tail_only opening, which carries nothing to check", () => {
    // Arrange.
    const request = create(shimv1.StartTurnRequestSchema, {
      turn: create(conversationv1.TurnIdSchema, { value: "t" }),
      said: requests.said(),
      origin: conversationv1.PromptOrigin.USER_SENT,
      opening: { case: "tailOnly", value: create(shimv1.StartTurnTailOnlySchema, {}) },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateStartTurnRequest(request))).toBeUndefined();
  });
});

describe("validateWatchAgentRequest", () => {
  it("accepts an UNSET target, which means the session's prompt thread", () => {
    // Arrange, Act, Assert.
    expect(
      codeOf(() => validate.validateWatchAgentRequest(requests.watchAgentRequest())),
    ).toBeUndefined();
  });

  it("refuses a target that is present but empty", () => {
    // Arrange.
    const request = create(shimv1.WatchAgentRequestSchema, {
      target: create(conversationv1.AgentIdSchema, { value: "" }),
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateWatchAgentRequest(request))).toBe(Code.InvalidArgument);
  });

  it("accepts a tail_only opening, which carries nothing to check", () => {
    // Arrange.
    const request = create(shimv1.WatchAgentRequestSchema, {
      opening: { case: "tailOnly", value: create(shimv1.WatchAgentTailOnlySchema, {}) },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateWatchAgentRequest(request))).toBeUndefined();
  });
});

describe("validateUpdateAgentRequest", () => {
  it("refuses a request carrying no input at all", () => {
    // Arrange.
    const request = create(shimv1.UpdateAgentRequestSchema, {});

    // Act, Assert.
    expect(codeOf(() => validate.validateUpdateAgentRequest(request))).toBe(Code.InvalidArgument);
  });
});

describe("validateKillTurnRequest", () => {
  it("refuses a kill naming no turn", () => {
    // Arrange.
    const request = create(shimv1.KillTurnRequestSchema, { force: true });

    // Act, Assert.
    expect(codeOf(() => validate.validateKillTurnRequest(request))).toBe(Code.InvalidArgument);
  });
});

describe("validateRollBackSessionRequest", () => {
  it("accepts a legal rollback", () => {
    // Arrange.
    const request = requests.rollBackSessionRequest();

    // Act, Assert.
    expect(codeOf(() => validate.validateRollBackSessionRequest(request))).toBeUndefined();
  });

  it("refuses a rollback naming no turn to cut before", () => {
    // Arrange.
    const request = requests.rollBackSessionRequest();
    request.toBefore = undefined;

    // Act, Assert.
    expect(codeOf(() => validate.validateRollBackSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses a dropped turn with an empty id", () => {
    // Arrange.
    const request = requests.rollBackSessionRequest();
    request.droppedTurns.push(create(conversationv1.TurnIdSchema, { value: "" }));

    // Act, Assert.
    expect(codeOf(() => validate.validateRollBackSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses dropped turns that do not begin with the turn cut before", () => {
    // Arrange.
    const request = requests.rollBackSessionRequest();
    request.droppedTurns = [create(conversationv1.TurnIdSchema, { value: "turn-2" })];

    // Act, Assert.
    expect(codeOf(() => validate.validateRollBackSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses a rollback that says neither keep nor restore", () => {
    // Arrange.
    const request = requests.rollBackSessionRequest();
    request.files = { case: undefined };

    // Act, Assert.
    expect(codeOf(() => validate.validateRollBackSessionRequest(request))).toBe(Code.InvalidArgument);
  });
});

describe("validateWatchBashRequest", () => {
  it("refuses a watch naming no work", () => {
    // Arrange.
    const request = create(shimv1.WatchBashRequestSchema, {});

    // Act, Assert.
    expect(codeOf(() => validate.validateWatchBashRequest(request))).toBe(Code.InvalidArgument);
  });
});

describe("validateStopBashRequest", () => {
  it("refuses a stop naming no work", () => {
    // Arrange.
    const request = create(shimv1.StopBashRequestSchema, {});

    // Act, Assert.
    expect(codeOf(() => validate.validateStopBashRequest(request))).toBe(Code.InvalidArgument);
  });
});

describe("validateDetachForegroundRequest", () => {
  it("refuses a detach naming no unit", () => {
    // Arrange.
    const request = create(shimv1.DetachForegroundRequestSchema, {});

    // Act, Assert.
    expect(codeOf(() => validate.validateDetachForegroundRequest(request))).toBe(
      Code.InvalidArgument,
    );
  });
});

describe("validateReviseResponseRequest", () => {
  it("accepts a response and an instruction", () => {
    // Arrange, Act, Assert.
    expect(codeOf(() => validate.validateReviseResponseRequest(requests.reviseResponseRequest()))).toBeUndefined();
  });

  it("refuses a revision naming no response", () => {
    // Arrange.
    const request = create(shimv1.ReviseResponseRequestSchema, { instruction: requests.reviseResponseRequest().instruction });

    // Act, Assert.
    expect(codeOf(() => validate.validateReviseResponseRequest(request))).toBe(Code.InvalidArgument);
  });

  it("refuses a revision with no instruction", () => {
    // Arrange.
    const request = create(shimv1.ReviseResponseRequestSchema, { response: requests.reviseResponseRequest().response });

    // Act, Assert.
    expect(codeOf(() => validate.validateReviseResponseRequest(request))).toBe(Code.InvalidArgument);
  });
});

describe("validateStartSessionRequest cold remediation", () => {
  /** The refusal's message, so a field path can be asserted. */
  function messageOf(act: () => void): string | undefined {
    try {
      act();
      return undefined;
    } catch (err) {
      return ConnectError.from(err).message;
    }
  }

  /** A resume naming a vendor session, with whatever remediation is given. */
  function resumeWith(
    coldRemediation: conversationv1.SessionColdRemediation | undefined,
  ): shimv1.StartSessionRequest {
    return create(shimv1.StartSessionRequestSchema, {
      workspaceName: "parser-fix",
      profile: agentProfile(),
      source: {
        case: "resume",
        value: create(shimv1.StartSessionResumeSchema, {
          vendorSessionId: "vendor-1",
          coldRemediation,
        }),
      },
    });
  }

  it("accepts a resume whose remediation names an arm", () => {
    // Arrange.
    const request = resumeWith(
      create(conversationv1.SessionColdRemediationSchema, {
        remediation: { case: "pay", value: create(conversationv1.SessionColdPaySchema, {}) },
      }),
    );

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBeUndefined();
  });

  it("refuses a resume whose remediation has no arm set", () => {
    // Arrange.
    const request = resumeWith(create(conversationv1.SessionColdRemediationSchema, {}));

    // Act, Assert.
    expect(codeOf(() => validate.validateStartSessionRequest(request))).toBe(Code.InvalidArgument);
  });

  it("names the resume's own remediation path so the refusal is actionable", () => {
    // Arrange.
    const request = resumeWith(create(conversationv1.SessionColdRemediationSchema, {}));

    // Act, Assert.
    expect(messageOf(() => validate.validateStartSessionRequest(request))).toContain(
      "start_session.resume.cold_remediation",
    );
  });
});

describe("validateSummarizeConversationRequest", () => {
  /** A whole compact request of `resume-1`, edited by EDIT. */
  function summarizing(edit: (request: shimv1.SummarizeConversationRequest) => void = () => {}): shimv1.SummarizeConversationRequest {
    const request = create(shimv1.SummarizeConversationRequestSchema, {
      workspaceName: "parser-fix",
      profile: agentProfile(),
      summarizer: create(conversationv1.SessionColdCompactSchema, {
        model: create(conversationv1.AgentModelSchema, { name: "claude-haiku-4-5" }),
        scope: conversationv1.SessionCompactScope.ALL,
      }),
      use: { case: "compact", value: create(shimv1.SummarizeConversationCompactSchema, { vendorSessionId: "resume-1" }) },
    });
    edit(request);
    return request;
  }

  const cases: { name: string; request: shimv1.SummarizeConversationRequest; want: Code | undefined }[] = [
    { name: "accepts a compact naming a conversation and a whole summarizer", request: summarizing(), want: undefined },
    {
      name: "accepts a carry naming a conversation",
      request: summarizing((request) => {
        request.use = { case: "carry", value: create(shimv1.SummarizeConversationCarrySchema, { vendorSessionId: "main-1" }) };
      }),
      want: undefined,
    },
    {
      name: "refuses a request naming no workspace",
      request: summarizing((request) => {
        request.workspaceName = "";
      }),
      want: Code.InvalidArgument,
    },
    {
      name: "refuses a request with no profile",
      request: summarizing((request) => {
        request.profile = undefined;
      }),
      want: Code.InvalidArgument,
    },
    {
      name: "refuses a request with no summarizer",
      request: summarizing((request) => {
        request.summarizer = undefined;
      }),
      want: Code.InvalidArgument,
    },
    {
      name: "refuses a summarizer naming no model",
      request: summarizing((request) => {
        if (request.summarizer !== undefined) request.summarizer.model = undefined;
      }),
      want: Code.InvalidArgument,
    },
    {
      name: "refuses a summarizer whose scope is unspecified",
      request: summarizing((request) => {
        if (request.summarizer !== undefined) request.summarizer.scope = conversationv1.SessionCompactScope.UNSPECIFIED;
      }),
      want: Code.InvalidArgument,
    },
    {
      name: "refuses a request naming no use",
      request: summarizing((request) => {
        request.use = { case: undefined };
      }),
      want: Code.InvalidArgument,
    },
    {
      name: "refuses a compact naming no conversation",
      request: summarizing((request) => {
        request.use = { case: "compact", value: create(shimv1.SummarizeConversationCompactSchema, { vendorSessionId: "" }) };
      }),
      want: Code.InvalidArgument,
    },
    {
      name: "refuses a compact naming an empty rolled-back turn",
      request: summarizing((request) => {
        request.use = {
          case: "compact",
          value: create(shimv1.SummarizeConversationCompactSchema, {
            vendorSessionId: "resume-1",
            rolledBackTurns: [create(conversationv1.TurnIdSchema, { value: "" })],
          }),
        };
      }),
      want: Code.InvalidArgument,
    },
    {
      name: "refuses a carry naming no conversation",
      request: summarizing((request) => {
        request.use = { case: "carry", value: create(shimv1.SummarizeConversationCarrySchema, { vendorSessionId: "" }) };
      }),
      want: Code.InvalidArgument,
    },
  ];
  for (const tc of cases) {
    it(tc.name, () => {
      // Act, Assert
      expect(codeOf(() => validate.validateSummarizeConversationRequest(tc.request))).toBe(tc.want);
    });
  }
});

describe("validateWatchAgentRequest known_through", () => {
  it("refuses a known_through pointer that is present but empty", () => {
    // Arrange.
    const request = create(shimv1.WatchAgentRequestSchema, {
      opening: { case: "knownThrough", value: create(conversationv1.HistoryPointerSchema, { value: "" }) },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateWatchAgentRequest(request))).toBe(Code.InvalidArgument);
  });

  it("accepts a known_through pointer the store served", () => {
    // Arrange.
    const request = create(shimv1.WatchAgentRequestSchema, {
      opening: { case: "knownThrough", value: create(conversationv1.HistoryPointerSchema, { value: "p-1" }) },
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateWatchAgentRequest(request))).toBeUndefined();
  });
});

describe("validateUpdateAgentRequest target", () => {
  it("refuses a target that is present but empty", () => {
    // An empty id is a sentinel, not the unset that addresses the main agent.
    // Arrange.
    const request = create(shimv1.UpdateAgentRequestSchema, {
      target: create(conversationv1.AgentIdSchema, { value: "" }),
      input: create(conversationv1.AgentInputSchema, {
        input: { case: "stop", value: create(conversationv1.AgentStopSchema, {}) },
      }),
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateUpdateAgentRequest(request))).toBe(Code.InvalidArgument);
  });

  it("accepts a named sub-agent target", () => {
    // Arrange.
    const request = create(shimv1.UpdateAgentRequestSchema, {
      target: create(conversationv1.AgentIdSchema, { value: "a-1" }),
      input: create(conversationv1.AgentInputSchema, {
        input: { case: "stop", value: create(conversationv1.AgentStopSchema, {}) },
      }),
    });

    // Act, Assert.
    expect(codeOf(() => validate.validateUpdateAgentRequest(request))).toBeUndefined();
  });
});

describe("validateGetForkPointRequest", () => {
  it("accepts the empty request", () => {
    // Arrange, Act, Assert.
    expect(codeOf(() => validate.validateGetForkPointRequest(requests.getForkPointRequest()))).toBeUndefined();
  });
});

describe("validateForkSessionRequest", () => {
  /** A fork request with `edit` applied to an otherwise legal one. */
  function forkRequest(edit: (request: shimv1.ForkSessionRequest) => void): shimv1.ForkSessionRequest {
    const request = requests.forkSessionRequest();
    edit(request);
    return request;
  }

  function record(value: string): shimv1.ForkRecordToken {
    return create(shimv1.ForkRecordTokenSchema, { value });
  }

  it.each([
    { name: "a whole fork", edit: (_r: shimv1.ForkSessionRequest): void => undefined },
    {
      name: "a fork through a record",
      edit: (r: shimv1.ForkSessionRequest): void => {
        r.point = create(shimv1.ForkPointSchema, {
          extent: { case: "throughRecord", value: create(shimv1.ForkPointThroughRecordSchema, { record: record("u1") }) },
        });
      },
    },
    {
      name: "a fork before a record",
      edit: (r: shimv1.ForkSessionRequest): void => {
        r.point = create(shimv1.ForkPointSchema, {
          extent: { case: "beforeRecord", value: create(shimv1.ForkPointBeforeRecordSchema, { record: record("u1") }) },
        });
      },
    },
  ])("accepts $name", ({ edit }) => {
    // Arrange.
    const request = forkRequest(edit);

    // Act, Assert.
    expect(codeOf(() => validate.validateForkSessionRequest(request))).toBeUndefined();
  });

  it.each([
    { name: "an empty parent session id", edit: (r: shimv1.ForkSessionRequest): void => void (r.parentVendorSessionId = "") },
    { name: "an empty parent directory", edit: (r: shimv1.ForkSessionRequest): void => void (r.parentWorkspaceDir = "") },
    { name: "an empty parent account root", edit: (r: shimv1.ForkSessionRequest): void => void (r.parentAccountRoot = "") },
    { name: "no point", edit: (r: shimv1.ForkSessionRequest): void => void (r.point = undefined) },
    { name: "a point with no extent", edit: (r: shimv1.ForkSessionRequest): void => void (r.point = create(shimv1.ForkPointSchema, {})) },
    {
      name: "a cut with no record",
      edit: (r: shimv1.ForkSessionRequest): void => {
        r.point = create(shimv1.ForkPointSchema, {
          extent: { case: "throughRecord", value: create(shimv1.ForkPointThroughRecordSchema, {}) },
        });
      },
    },
    {
      name: "a cut at an empty record",
      edit: (r: shimv1.ForkSessionRequest): void => {
        r.point = create(shimv1.ForkPointSchema, {
          extent: { case: "beforeRecord", value: create(shimv1.ForkPointBeforeRecordSchema, { record: record("") }) },
        });
      },
    },
  ])("refuses $name", ({ edit }) => {
    // Arrange.
    const request = forkRequest(edit);

    // Act, Assert.
    expect(codeOf(() => validate.validateForkSessionRequest(request))).toBe(Code.InvalidArgument);
  });
});
