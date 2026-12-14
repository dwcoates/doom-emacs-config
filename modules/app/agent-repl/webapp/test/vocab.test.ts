// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { RosterRowSchema } from "../../proto/gen/ts/frontend/v1/sidebar_pb";
import { FooterStatusSchema } from "../../proto/gen/ts/frontend/v1/footer_pb";
import {
  FeedOutcomeMarkerSchema,
  FeedShellSchema,
  FeedShellSettledSchema,
  FeedShellCompletedSchema,
  FeedSubagentSchema,
  FeedSubagentSettledSchema,
} from "../../proto/gen/ts/frontend/v1/feed_pb";
import renderColors from "../../proto/vocab/render-colors.json";
import paintClasses from "../../proto/vocab/paint-classes.json";
import { MalformedView } from "../src/rpc/malformed.js";
import { ForwardingLogger, setLogger } from "../src/log.js";
import { mediaBlocksOf } from "./css-text.js";
import {
  COLOR_THEMES,
  COLOR_TOKENS,
  INK_TOKENS,
  colorValue,
  colorValuesStylesheet,
  installColorValues,
  FEED_MERGE_HEAD_GLYPH,
  composerClosedFor,
  FEED_OUTCOME_MARKER_GLYPH_KEYS,
  FEED_OUTCOME_MARKER_KEYS,
  feedOutcomeMarkerColor,
  feedOutcomeMarkerGlyph,
  FEED_SHELL_DOT_KEYS,
  FEED_SUBAGENT_DOT_KEYS,
  feedShellDotColor,
  feedSubagentDotColor,
  PAINT_CLASS_NAMES,
  TOPBAR_TONES,
  failureSideColor,
  footerStatusColor,
  footerStepColor,
  vendorWaitGraceColor,
  mergeGlyph,
  glyphInk,
  oneShotGlyphArm,
  pausedMergeMark,
  gateGlyph,
  paintClass,
  protoArmName,
  rosterStatusColor,
  statusStepKey,
  toneClass,
  wireColor,
  topbarConnectivityColor,
  topbarTone,
} from "../src/vocab.js";

/** THEME's part of the generated token sheet CSS: the light tokens ahead of the dark-theme block, the dark ones inside it. */
function themeBlock(css: string, theme: (typeof COLOR_THEMES)[number]): string {
  const [dark] = mediaBlocksOf("prefers-color-scheme: dark", css);
  if (dark === undefined) throw new Error("the token sheet has no dark-theme block");
  return theme === "light" ? css.slice(0, dark.start) : dark.body;
}

/** The proto (snake_case) arm names of the named oneof on a generated schema. */
function oneofArmNames(schema: { oneofs: readonly { name: string; fields: readonly { name: string }[] }[] }, oneof: string): string[] {
  const group = schema.oneofs.find((o) => o.name === oneof);
  if (group === undefined) throw new Error(`no oneof '${oneof}' on the schema`);
  return group.fields.map((f) => f.name).sort();
}

describe("protoArmName", () => {
  const cases: ReadonlyArray<[string, string]> = [
    ["idleAsync", "idle_async"],
    ["mergeEnqueuing", "merge_enqueuing"],
    ["vendorBlocked", "vendor_blocked"],
    ["ready", "ready"],
    ["startFailed", "start_failed"],
  ];
  for (const [generated, proto] of cases) {
    it(`spells ${generated} as ${proto}`, () => {
      expect(protoArmName(generated)).toBe(proto);
    });
  }
});

describe("roster_status is the RosterRow.status arm set, row for row", () => {
  it("names every arm the proto declares", () => {
    // ARRANGE / ACT
    const armsInProto = oneofArmNames(RosterRowSchema, "status");
    const keysInFile = Object.keys(renderColors.roster_status).sort();
    // ASSERT
    expect(keysInFile).toEqual(armsInProto);
  });

  it("resolves a color for every arm through the accessor", () => {
    const group = RosterRowSchema.oneofs.find((o) => o.name === "status");
    const unresolved = (group?.fields ?? [])
      .map((f) => f.localName)
      .filter((arm) => {
        try {
          rosterStatusColor(arm);
          return false;
        } catch {
          return true;
        }
      });
    expect(unresolved).toEqual([]);
  });
});

describe("footer_status is the FooterStatus.status arm set, row for row", () => {
  it("names every arm the proto declares", () => {
    const armsInProto = oneofArmNames(FooterStatusSchema, "status");
    const keysInFile = Object.keys(renderColors.footer_status).sort();
    expect(keysInFile).toEqual(armsInProto);
  });

  it("resolves a color for every arm through the accessor", () => {
    const group = FooterStatusSchema.oneofs.find((o) => o.name === "status");
    const unresolved = (group?.fields ?? [])
      .map((f) => f.localName)
      .filter((arm) => {
        try {
          footerStatusColor(arm);
          return false;
        } catch {
          return true;
        }
      });
    expect(unresolved).toEqual([]);
  });
});

describe("rosterStatusColor", () => {
  const cases: ReadonlyArray<[string, string]> = [
    // A BOOTING SESSION IS GREY (owner ruling, 2026-10-13): never a fault.
    ["init", "none"],
    ["inactive", "none"],
    // A TERMINAL MERGE IS GREEN either way (owner ruling, 2026-10-13).
    ["mergeFailed", "green"],
    ["coldGate", "green"],
    // A VENDOR FAULT IS TURQUOISE (owner ruling, 2026-10-02): the workspace
    // stays usable and its prompts are held until the vendor serves.
    ["vendorBlocked", "turquoise"],
    ["vendorFault", "turquoise"],
    ["apiRetrying", "turquoise"],
    // A NETWORK FAULT IS BLUE: nothing that needs the network can work.
    ["networkFault", "blue"],
    ["thinking", "red"],
    // EVERY WAIT ON THE VENDOR IS GREY (owner ruling, 2026-11-30): the
    // workspace turns red only once the vendor answers.
    ["submitting", "blue"],
    ["awaitingResponse", "blue"],
    ["vendorSilent", "blue"],
    ["idleAsync", "yellow"],
    ["ready", "green"],
    ["merging", "purple"],
    ["turnFailed", "turquoise"],
    ["none", "none"],
  ];
  for (const [arm, color] of cases) {
    it(`paints ${arm} ${color}`, () => {
      expect(rosterStatusColor(arm)).toBe(color);
    });
  }

  it("refuses an arm the vocabulary does not carry", () => {
    expect(() => rosterStatusColor("hibernated")).toThrow(MalformedView);
  });
});

describe("footerStatusColor", () => {
  it("paints merging purple, the same as the roster's merging", () => {
    expect(footerStatusColor("merging")).toBe("purple");
    expect(rosterStatusColor("merging")).toBe("purple");
  });

  it("paints a failed turn turquoise, the same as the roster's turn_failed", () => {
    expect(footerStatusColor("turnFailed")).toBe("turquoise");
    expect(rosterStatusColor("turnFailed")).toBe("turquoise");
  });

  it("paints a degraded view turquoise, the same as the roster's degraded", () => {
    expect(footerStatusColor("degraded")).toBe("turquoise");
    expect(rosterStatusColor("degraded")).toBe("turquoise");
  });

  it("paints a vendor fault turquoise, the same as the roster's vendor_fault", () => {
    expect(footerStatusColor("vendorFault")).toBe("turquoise");
    expect(rosterStatusColor("vendorFault")).toBe("turquoise");
  });

  it("paints a network fault blue, the same as the roster's network_fault", () => {
    expect(footerStatusColor("networkFault")).toBe("blue");
    expect(rosterStatusColor("networkFault")).toBe("blue");
  });

  it("paints an agent-repl fault blue, the same as the roster's link arms", () => {
    expect(footerStatusColor("agentReplFault")).toBe("blue");
    expect(rosterStatusColor("severed")).toBe("blue");
  });

  it("refuses an arm the vocabulary does not carry", () => {
    expect(() => footerStatusColor("hibernating")).toThrow(MalformedView);
  });
});

describe("topbarConnectivityColor", () => {
  const cases: ReadonlyArray<[string, string]> = [
    ["connected", "green"],
    ["connecting", "blue"],
    ["severed", "blue"],
    ["dead", "blue"],
    ["noSession", "none"],
  ];
  for (const [arm, color] of cases) {
    it(`paints ${arm} ${color}`, () => {
      expect(topbarConnectivityColor(arm)).toBe(color);
    });
  }
});

describe("topbarTone", () => {
  for (const tone of TOPBAR_TONES) {
    it(`accepts the declared tone ${tone}`, () => {
      expect(topbarTone(tone)).toBe(tone);
    });
  }

  it("refuses teal, which the stale topbar.proto comment still lists", () => {
    expect(() => topbarTone("teal")).toThrow(MalformedView);
  });

  it("refuses an empty tone", () => {
    expect(() => topbarTone("")).toThrow(MalformedView);
  });
});

describe("gateGlyph", () => {
  it("names the exclaim glyph for a pending permission", () => {
    expect(gateGlyph("permission")).toBe("exclaim");
  });

  it("names the ask glyph for a pending question", () => {
    expect(gateGlyph("question")).toBe("ask");
  });

  it("names no glyph for an arm that is no gate", () => {
    expect(gateGlyph("waiting")).toBeUndefined();
  });
});

// EVERY WAIT ON THE VENDOR IS GREY (owner ruling, 2026-11-30): the strip takes
// a step's own color where `footer_steps` names one, else its status's.
describe("footerStepColor", () => {
  it.each([
    ["working", "submitting", "blue"],
    ["working", "waiting", "blue"],
    ["working", "thinking", "red"],
    ["working", undefined, "red"],
    ["idle", "done", "green"],
  ] as const)("paints %s · %s %s", (arm, step, color) => {
    expect(footerStepColor(arm, step)).toBe(color);
  });

  it("refuses an arm the shared vocabulary has no color for", () => {
    expect(() => footerStepColor("hibernated", "waiting")).toThrow(MalformedView);
  });

  it.each(["submitting", "waiting"])("paints %s the vendor-wait grace's color within the grace", (step) => {
    expect(footerStepColor("working", step, true)).toBe(renderColors.vendor_wait_grace.color);
  });

  it("names the working color as the grace's color", () => {
    expect(vendorWaitGraceColor()).toBe(footerStepColor("working", "thinking"));
  });
});

describe("glyphInk", () => {
  it.each([
    ["mergeFailed", "red"],
    ["compacting", "orange"],
  ])("inks %s's mark %s", (arm, ink) => {
    expect(glyphInk(arm)).toBe(ink);
  });

  it("names no ink for an arm whose mark takes its own color", () => {
    expect(glyphInk("thinking")).toBeUndefined();
    expect(glyphInk("vendorSilent")).toBeUndefined();
  });
});

describe("oneShotGlyphArm", () => {
  it.each(["submitting", "awaitingResponse", "thinking", "clearing"])("draws the one-shot glyph on %s", (arm) => {
    expect(oneShotGlyphArm(arm)).toBe(true);
  });

  it.each(["compacting", "permission", "idleAsync", "merging", "mergeQueued", "done"])(
    "draws the arm's own mark on %s",
    (arm) => {
      expect(oneShotGlyphArm(arm)).toBe(false);
    },
  );
});

describe("pausedMergeMark", () => {
  it("is the file's still amber ink", () => {
    expect(pausedMergeMark()).toEqual({ ink: "amber", motion: "still" });
  });

  it("reads the file's section rather than a local copy", () => {
    expect(pausedMergeMark()).toEqual({
      ink: renderColors.paused_merge_mark.ink,
      motion: renderColors.paused_merge_mark.motion,
    });
  });
});

describe("mergeGlyph", () => {
  const cases: ReadonlyArray<[string, string]> = [
    ["mergeQueued", "merge"],
    ["merging", "exchange"],
    ["mergeFailed", "merge"],
    ["merged", "merge"],
  ];
  for (const [arm, glyph] of cases) {
    it(`reports ${arm} with the ${glyph} glyph`, () => {
      expect(mergeGlyph(arm)).toBe(glyph);
    });
  }

  it("refuses a non-merge arm, which has no glyph to report with", () => {
    expect(() => mergeGlyph("ready")).toThrow(MalformedView);
  });

  it("names the feed merge head's own glyph", () => {
    expect(FEED_MERGE_HEAD_GLYPH).toBe("merge");
  });
});

describe("failureSideColor", () => {
  const cases: ReadonlyArray<[Parameters<typeof failureSideColor>[0], string]> = [
    ["machinery", "blue"],
    ["vendor", "purple"],
    ["client_local", "blue"],
  ];
  for (const [side, color] of cases) {
    it(`paints ${side} ${color}`, () => {
      expect(failureSideColor(side)).toBe(color);
    });
  }
});

describe("toneClass", () => {
  it("names the one class set the chassis defines", () => {
    expect(toneClass("blue")).toBe("tone-blue");
  });
});

describe("paintClass", () => {
  it("loads the whole syntax family", () => {
    expect(PAINT_CLASS_NAMES).toEqual(expect.arrayContaining(paintClasses.syntax));
  });

  it("loads the whole ansi family", () => {
    expect(PAINT_CLASS_NAMES).toEqual(expect.arrayContaining(paintClasses.ansi));
  });

  it("reads the empty string as plain, the wire's one spelling of unstyled", () => {
    expect(paintClass("")).toBeNull();
  });

  it("prefixes a syntax class", () => {
    expect(paintClass("keyword")).toBe("paint-keyword");
  });

  it("prefixes an ansi class", () => {
    expect(paintClass("ansi-fg-bright-red")).toBe("paint-ansi-fg-bright-red");
  });

  it("draws an unknown class unstyled rather than throwing", () => {
    expect(paintClass("nonesuch")).toBeNull();
  });

  it("warns once about an unknown class so the drift stays visible", () => {
    // ARRANGE
    const lines: Array<[string, string]> = [];
    setLogger(new ForwardingLogger(async () => "accepted", (level, line) => lines.push([level, line])));
    // ACT
    paintClass("also-nonesuch");
    // ASSERT
    expect(lines.filter(([level]) => level === "warn")).toHaveLength(1);
  });
});

describe("failureSideColor: a side the color table does not name", () => {
  it("refuses a side with no row rather than painting it a default", () => {
    // ARRANGE / ACT / ASSERT
    expect(() => failureSideColor("nonesuch" as never)).toThrow(MalformedView);
  });

  it("names the vocab file and the side in the refusal", () => {
    // ARRANGE / ACT
    try {
      failureSideColor("nonesuch" as never);
      expect.unreachable();
    } catch (err) {
      // ASSERT
      expect((err as MalformedView).path).toBe("render-colors.json#failure_sides");
    }
  });
});

/**
 * THE FEED WORK DOTS (owner request, 2026-10-01): one row per head state, the
 * `live` arm plus every settled outcome arm, row for row against the schema.
 */
describe("feed_subagent_dot and feed_shell_dot are their heads' state arms, row for row", () => {
  /** `live` plus the settled outcome arms, the state the dot is keyed by. */
  const dotStates = (
    head: Parameters<typeof oneofArmNames>[0],
    settled: Parameters<typeof oneofArmNames>[0],
  ): string[] => [...oneofArmNames(head, "state").filter((arm) => arm !== "settled"), ...oneofArmNames(settled, "outcome")].sort();

  it("names every subagent head state", () => {
    expect([...FEED_SUBAGENT_DOT_KEYS].sort()).toEqual(dotStates(FeedSubagentSchema, FeedSubagentSettledSchema));
  });

  it("names every shell head state", () => {
    // A completed run's daemon judgment refines its key (`completed_failed`).
    const judged = oneofArmNames(FeedShellCompletedSchema, "judgment").map((arm) => `completed_${arm}`);
    expect([...FEED_SHELL_DOT_KEYS].sort()).toEqual([...dotStates(FeedShellSchema, FeedShellSettledSchema), ...judged].sort());
  });

  it("spends only the file's colors or none", () => {
    const allowed = ["none", ...renderColors.colors];
    const used = [...Object.values(renderColors.feed_subagent_dot), ...Object.values(renderColors.feed_shell_dot)];
    expect(used.filter((c) => !allowed.includes(c))).toEqual([]);
  });

  it.each([
    ["live", "green"],
    ["succeeded", "none"],
    ["failed", "red"],
    ["cancelled", "none"],
    ["lost", "blue"],
  ])("paints a subagent head %s %s", (state, color) => {
    expect(feedSubagentDotColor(state)).toBe(color);
  });

  it.each([
    ["live", "green"],
    ["completed", "none"],
    ["cancelled", "none"],
    ["lost", "blue"],
  ])("paints a shell head %s %s", (state, color) => {
    expect(feedShellDotColor(state)).toBe(color);
  });

  it("refuses a state the table does not name", () => {
    expect(() => feedSubagentDotColor("nonesuch")).toThrow(MalformedView);
  });
});

describe("composerClosedFor", () => {
  // THE FAULT DOMAINS (owner ruling, 2026-10-02): an agent-repl fault and a
  // network fault are blue and close the composer; a vendor fault is
  // turquoise and leaves it open, its prompts held until the vendor serves.
  it.each([
    ["an agent-repl fault", "agentReplFault", "severed", true],
    ["an impaired daemon", "agentReplFault", "daemonImpaired", true],
    ["a network fault", "networkFault", "offline", true],
    ["a vendor or account block", "vendorFault", "usageLimit", false],
    ["a vendor start being retried", "vendorFault", "vendorRetry", false],
    ["a vendor that refused to start", "vendorFault", "vendorRejection", false],
    ["a call the vendor retries", "vendorFault", "apiRetrying", false],
    ["a finish under way", "finishing", "blocked", true],
    ["a standing finish waiting, which a prompt withdraws", "finishing", "waiting", false],
    ["a turn that died with agent-repl's machinery", "agentReplFault", "turnDied", false],
    ["a red status", "working", undefined, false],
    ["a merge in flight, purple, holding its prompts", "merging", "testing", false],
    ["a stopped merge that failed", "mergeFailed", "conflicts", false],
    ["a landed merge", "merged", undefined, false],
    ["a degraded session, still usable", "degraded", "observation", false],
    ["a failed turn's idle end", "turnFailed", undefined, false],
    ["a green idle workspace", "idle", "ready", false],
  ])("%s", (_name, arm, substatus, closed) => {
    // Act
    const got = composerClosedFor(arm, substatus);

    // Assert
    expect(got).toBe(closed);
  });

  it("declares the turn-died fault (owner ruling 2026-10-06) and the standing finish as its composer-open exceptions", () => {
    // Assert
    expect(renderColors.composer_open_substatuses).toEqual({ agent_repl_fault: ["turn_died"], finishing: ["waiting"] });
  });
});

describe("the outcome marker's families", () => {
  it("colors every family the schema declares, and no other", () => {
    expect([...FEED_OUTCOME_MARKER_KEYS].sort()).toEqual(oneofArmNames(FeedOutcomeMarkerSchema, "family").sort());
  });

  it("names a glyph for every family the schema declares, and no other", () => {
    expect([...FEED_OUTCOME_MARKER_GLYPH_KEYS].sort()).toEqual(oneofArmNames(FeedOutcomeMarkerSchema, "family").sort());
  });

  it.each([
    ["neutral", "none", "stop"],
    ["vendorFault", "turquoise", "diamond"],
    ["agentReplFault", "blue", "cross"],
  ])("paints the %s family %s with the %s glyph", (family, color, glyph) => {
    expect([feedOutcomeMarkerColor(family), feedOutcomeMarkerGlyph(family)]).toEqual([color, glyph]);
  });

  it("spends only the file's colors or none", () => {
    const allowed = ["none", ...renderColors.colors];
    expect(Object.values(renderColors.feed_outcome_marker).filter((c) => !allowed.includes(c))).toEqual([]);
  });

  it("refuses a family the table does not color", () => {
    expect(() => feedOutcomeMarkerColor("nonesuch")).toThrow(MalformedView);
  });

  it("refuses a family the table names no glyph for", () => {
    expect(() => feedOutcomeMarkerGlyph("nonesuch")).toThrow(MalformedView);
  });
});

describe("color_values, each color's one value per theme", () => {
  const COLORS = Object.keys(COLOR_TOKENS) as (keyof typeof COLOR_TOKENS)[];
  const CASES = COLOR_THEMES.flatMap((theme) => COLORS.map((color) => [theme, color] as const));

  it("names a token for exactly the file's colors", () => {
    // Arrange / Act
    const named = Object.keys(COLOR_TOKENS).sort();

    // Assert
    expect(named).toEqual([...renderColors.colors].sort());
  });

  it("names a token for exactly the glyph-only inks the file gives a value", () => {
    // Arrange
    const valued = Object.keys(renderColors.color_values.dark).filter((name) => !renderColors.colors.includes(name));

    // Act
    const named = Object.keys(INK_TOKENS).sort();

    // Assert
    expect(named).toEqual(valued.sort());
  });

  it.each(COLOR_THEMES)("defines the %s theme's compaction orange from the file", (theme) => {
    // Arrange
    const css = colorValuesStylesheet();
    const block = themeBlock(css, theme);

    // Act
    const declared = block.includes(`--compact-rule: ${colorValue(theme, "orange")};`);

    // Assert
    expect(declared).toBe(true);
  });

  it.each(CASES)("reads the %s value of %s from the file", (theme, color) => {
    // Arrange
    const values: Record<string, Record<string, string>> = renderColors.color_values;

    // Act
    const got = colorValue(theme, color);

    // Assert
    expect(got).toBe(values[theme][color]);
  });

  it("refuses a color the file gives no value", () => {
    // Arrange
    const unknown = "chartreuse" as keyof typeof COLOR_TOKENS;

    // Act / Assert
    expect(() => colorValue("dark", unknown)).toThrow(/no dark value for 'chartreuse'/);
  });

  it.each(CASES)("defines the %s theme's %s token from the file", (theme, color) => {
    // Arrange
    const css = colorValuesStylesheet();
    const block = themeBlock(css, theme);

    // Act
    const declared = block.includes(`${COLOR_TOKENS[color]}: ${colorValue(theme, color)};`);

    // Assert
    expect(declared).toBe(true);
  });

  it("installs the tokens as the head's first stylesheet, ahead of every rule that reads them", () => {
    // Arrange
    const doc = document.implementation.createHTMLDocument("vocab");
    doc.head.append(doc.createElement("link"));

    // Act
    installColorValues(doc);

    // Assert
    const first = doc.head.firstElementChild as HTMLStyleElement;
    expect([first.tagName, first.dataset.source, first.textContent]).toEqual([
      "STYLE",
      "render-colors.json#color_values",
      colorValuesStylesheet(),
    ]);
  });
});

describe("statusStepKey", () => {
  it("joins the arm and the step with a slash", () => {
    // Arrange / Act / Assert
    expect(statusStepKey("merging", "awaitingFree")).toBe("merging/awaitingFree");
  });

  it("keeps different pairs apart", () => {
    // Arrange / Act / Assert
    expect(statusStepKey("idle", "done")).not.toBe(statusStepKey("idle", "ready"));
  });
});

describe("wireColor", () => {
  it.each(["none", "blue", "purple", "red", "turquoise", "yellow", "green"])("accepts the declared color %s", (name) => {
    expect(wireColor(name, "X.tone")).toBe(name);
  });

  it("refuses a color the vocabulary does not declare", () => {
    expect(() => wireColor("chartreuse", "X.tone")).toThrow(MalformedView);
  });
});
