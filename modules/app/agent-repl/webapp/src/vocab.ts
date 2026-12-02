/**
 * The shared rendering vocabulary, as typed accessors over the two JSON files
 * that ARE the contract.
 *
 * `proto/vocab/render-colors.json` and `proto/vocab/paint-classes.json` are
 * cross-language: Go, TypeScript and elisp each assert their own table against
 * the same file, row for row, which is the only mechanism that makes a
 * divergence between three renderers fail loudly instead of quietly. A
 * workspace that reads green in the webapp's rail and red in the Emacs tab bar
 * is the failure those files exist to prevent.
 *
 * THIS MODULE IS THE WEBAPP'S ONE READER OF THEM. A component asks for a
 * color by ARM NAME and gets one; it never keeps a local table, because a
 * local table is exactly the drift the files close off. The files pin WHICH
 * of the five colors a state takes, never the hex — `.tone-<color>` in the
 * stylesheet owns appearance.
 *
 * THERE IS NO TEAL. Five colors plus "none", and "none" is a real answer
 * rather than a gap: the merge states carry glyphs instead of spending a
 * color, and a workspace with no session has no lifecycle verdict to paint.
 *
 * ARMS ARRIVE IN GENERATED SPELLING. A consumer holds `row.status.case`,
 * which protobuf-es spells lowerCamel (`idleAsync`); the files are keyed by
 * the proto's own snake_case arm names (`idle_async`). The conversion happens
 * here, once, so no call site has to know there are two spellings.
 */
import renderColors from "../../proto/vocab/render-colors.json";
import paintClasses from "../../proto/vocab/paint-classes.json";
import { MalformedView } from "./rpc/malformed.js";
import { createLogger } from "./log.js";

const log = createLogger("webapp.vocab");

/** The six colors, plus the explicit absence of one. */
export type Color = "none" | "blue" | "purple" | "red" | "turquoise" | "yellow" | "green";

/** The three sides a failure can land on, from `failure_sides`. */
export type FailureSide = "machinery" | "vendor" | "client_local";

/** Every color name the shared vocabulary declares (`colors`), and `none`. */
const COLOR_NAMES: readonly string[] = ["none", ...renderColors.colors];

/**
 * The color a wire field names by NAME (`render-colors.json#colors`, or
 * `none`), checked:
 * a name the file does not declare is a MalformedView at PATH, never a guess.
 */
export function wireColor(name: string, path: string): Color {
  if (!COLOR_NAMES.includes(name)) {
    throw new MalformedView(path, `'${name}' is no color of render-colors.json`);
  }
  return name as Color;
}

/** The CSS class a color paints with. Defined once by the chassis. */
export function toneClass(color: Color): string {
  return `tone-${color}`;
}

/**
 * The proto arm name for a generated lowerCamel case name.
 *
 * protobuf-es derives `idleAsync` from `idle_async`, and this reverses it.
 * Purely mechanical: an uppercase letter becomes an underscore and its own
 * lowercase, which is exact for the arm names in this contract (no arm has a
 * digit group or an acronym run).
 */
export function protoArmName(generatedCase: string): string {
  return generatedCase.replace(/[A-Z]/g, (ch) => `_${ch.toLowerCase()}`);
}

/**
 * The key naming one step of one footer status arm, `arm/step`, both in the
 * generated spelling. Every table keyed by a (status, step) pair is keyed
 * through it, so the tables cannot disagree on the shape of a key.
 */
export function statusStepKey(armCase: string, stepCase: string): string {
  return `${armCase}/${stepCase}`;
}

const ROSTER_STATUS: Readonly<Record<string, Color>> = renderColors.roster_status as Record<string, Color>;
const FOOTER_STATUS: Readonly<Record<string, Color>> = renderColors.footer_status as Record<string, Color>;
const FOOTER_STEPS: Readonly<Record<string, Readonly<Record<string, Color>>>> = renderColors.footer_steps as Record<
  string,
  Record<string, Color>
>;
const VENDOR_WAIT_GRACE: Readonly<{ seconds: number; color: string }> = renderColors.vendor_wait_grace;
const TOPBAR_CONNECTIVITY: Readonly<Record<string, Color>> = renderColors.topbar_connectivity as Record<string, Color>;
const MERGE_GLYPHS: Readonly<Record<string, string>> = renderColors.merge_glyphs;
const GATE_GLYPHS: Readonly<Record<string, string>> = renderColors.gate_glyphs;
const GLYPH_INKS: Readonly<Record<string, string>> = renderColors.glyph_inks;
const ONE_SHOT_GLYPH_ARMS: readonly string[] = renderColors.one_shot_glyph_arms;
const PAUSED_MERGE_MARK: Readonly<{ ink: string; motion: string }> = renderColors.paused_merge_mark;
const FAILURE_SIDES: Readonly<Record<string, Color>> = renderColors.failure_sides as Record<string, Color>;
const FEED_SUBAGENT_DOT: Readonly<Record<string, Color>> = renderColors.feed_subagent_dot as Record<string, Color>;
const FEED_SHELL_DOT: Readonly<Record<string, Color>> = renderColors.feed_shell_dot as Record<string, Color>;
const FEED_OUTCOME_MARKER: Readonly<Record<string, Color>> =
  renderColors.feed_outcome_marker as Record<string, Color>;
const FEED_OUTCOME_MARKER_GLYPHS: Readonly<Record<string, string>> = renderColors.feed_outcome_marker_glyphs;

/** Every `feed_subagent_dot` key, for the row-for-row assertion. */
export const FEED_SUBAGENT_DOT_KEYS: readonly string[] = Object.keys(FEED_SUBAGENT_DOT);
/** Every `feed_shell_dot` key, for the row-for-row assertion. */
export const FEED_SHELL_DOT_KEYS: readonly string[] = Object.keys(FEED_SHELL_DOT);

/** Every `feed_outcome_marker` key, for the row-for-row assertion. */
export const FEED_OUTCOME_MARKER_KEYS: readonly string[] = Object.keys(FEED_OUTCOME_MARKER);
/** Every `feed_outcome_marker_glyphs` key, for the same assertion. */
export const FEED_OUTCOME_MARKER_GLYPH_KEYS: readonly string[] = Object.keys(FEED_OUTCOME_MARKER_GLYPHS);

/** The glyph NAME the feed's merge bubble head takes. */
export const FEED_MERGE_HEAD_GLYPH: string = renderColors.feed_merge_head_glyph;

/** Every `footer_status` key, for the same assertion on the footer. */
export const FOOTER_STATUS_ARMS: readonly string[] = Object.keys(FOOTER_STATUS);
/** The closed set of tones a received `TopbarConnectivity.tone` may name. */
export const TOPBAR_TONES: readonly string[] = renderColors.topbar_tones;

/**
 * The stylesheet token each color paints through: the `.tone-*` rules and
 * every other status use in `styles.css` read these, and nothing in
 * `styles.css` gives them a value.
 */
export const COLOR_TOKENS: Readonly<Record<Exclude<Color, "none">, string>> = {
  blue: "--init",
  purple: "--blocked",
  red: "--err",
  turquoise: "--turquoise",
  yellow: "--async",
  green: "--ok",
};

/**
 * The stylesheet token each glyph-only ink with a drawn value paints through:
 * the compaction orange, which the compacted rule and a compacting dot read.
 */
export const INK_TOKENS: Readonly<Record<"orange", string>> = {
  orange: "--compact-rule",
};

/** A name `color_values` gives a value: one of the six colors, or a glyph-only ink. */
export type ColorValueName = Exclude<Color, "none"> | keyof typeof INK_TOKENS;

/** The themes `color_values` carries, the light one first. */
export const COLOR_THEMES = ["light", "dark"] as const;

/**
 * A color's ONE value in THEME, from `render-colors.json#color_values`: the
 * value the Emacs tab bar fills with too, so a status is one color everywhere
 * (owner ruling, 2026-10-17). The file is checked in and validated by every
 * suite, so a missing value is a broken contract, never a runtime condition.
 */
export function colorValue(theme: (typeof COLOR_THEMES)[number], color: ColorValueName): string {
  const values: Readonly<Record<string, Record<string, string>>> = renderColors.color_values;
  const value = values[theme]?.[color];
  if (value === undefined) {
    throw new Error(`render-colors.json#color_values has no ${theme} value for '${color}'`);
  }
  return value;
}

/** The CSS defining every color token from `color_values`, in both themes. */
export function colorValuesStylesheet(): string {
  const block = (theme: (typeof COLOR_THEMES)[number]): string =>
    (Object.entries({ ...COLOR_TOKENS, ...INK_TOKENS }) as [ColorValueName, string][])
      .map(([color, token]) => `${token}: ${colorValue(theme, color)};`)
      .join(" ");
  return `:root { ${block("light")} }\n@media (prefers-color-scheme: dark) { :root { ${block("dark")} } }`;
}

/**
 * Define the color tokens on DOC, once, ahead of every stylesheet rule that
 * reads them: the page's one place a status color gets its value.
 */
export function installColorValues(doc: Document): void {
  const style = doc.createElement("style");
  style.dataset.source = "render-colors.json#color_values";
  style.textContent = colorValuesStylesheet();
  doc.head.prepend(style);
}

/**
 * The color a `RosterRow.status` arm paints the rail dot.
 *
 * ARM is the generated case name. An arm with no row here is a MalformedView
 * rather than a default: the file is the contract, and an unpainted dot that
 * silently picked grey is the drift this whole mechanism exists to catch.
 * The webapp takes NO surface overrides — its rail carries a glyph and a
 * status word beside every dot.
 */
export function rosterStatusColor(arm: string): Color {
  return lookup(ROSTER_STATUS, arm, "render-colors.json#roster_status");
}

/** The color a `FooterStatus.status` arm paints the footer strip. */
export function footerStatusColor(arm: string): Color {
  return lookup(FOOTER_STATUS, arm, "render-colors.json#footer_status");
}

/**
 * The color the footer strip takes while ARM stands on STEP, both in the
 * generated spelling: the step's own `render-colors.json#footer_steps` color
 * when it has one (owner ruling, 2026-11-30: `working · submitting` and
 * `working · waiting` are blue), else the arm's `footer_status` color.
 */
export function footerStepColor(arm: string, step?: string, withinGrace = false): Color {
  if (withinGrace) return vendorWaitGraceColor();
  const own = step === undefined ? undefined : FOOTER_STEPS[protoArmName(arm)]?.[protoArmName(step)];
  return own ?? footerStatusColor(arm);
}

/**
 * The color a wait on the vendor draws while it is younger than the grace
 * (`render-colors.json#vendor_wait_grace`, owner ruling 2026-12-01): the
 * footer's `working · submitting` and `working · waiting · awaiting_response`
 * steps carry `within_grace` for it, and the strip paints a step carrying it
 * this color instead of the blue its own row names. The daemon holds the
 * clock, and draws the roster row and every status mark `thinking` while the
 * grace stands, so no roster surface reads this.
 */
export function vendorWaitGraceColor(): Color {
  return VENDOR_WAIT_GRACE.color as Color;
}

/** Every `footer_steps` row, as `arm/step` in the proto spelling, for the row-for-row assertion. */
export const FOOTER_STEP_KEYS: readonly string[] = Object.entries(FOOTER_STEPS).flatMap(([arm, steps]) =>
  Object.keys(steps).map((step) => `${arm}/${step}`),
);

/** The footer colors under which a composer is closed. */
const COMPOSER_CLOSED_COLORS: readonly string[] = renderColors.composer_closed_colors;

/**
 * The DECLARED exceptions to the composer invariant: per footer status arm
 * (proto spelling), the substatus arms under which the composer stays open
 * although the status's color closes it.
 */
const COMPOSER_OPEN_SUBSTATUSES: Readonly<Record<string, readonly string[]>> =
  renderColors.composer_open_substatuses;

/**
 * Whether a composer is CLOSED while its footer reads ARM.
 *
 * THE COMPOSER INVARIANT (owner ruling, 2026-09-28): a composer is closed
 * exactly when the footer's status color is one of
 * `render-colors.json#composer_closed_colors` — blue, an unusable workspace.
 * A merge in flight (purple) leaves it open: its prompts are held. The gate is DERIVED from the color, never
 * from a list of arm names, so an arm cannot be drawn usable and gated shut,
 * or drawn unusable and left open. An arm the file has no color for is a
 * MalformedView, exactly as it is for the color itself.
 *
 * The one way a closing color leaves the composer open is a substatus
 * DECLARED in `render-colors.json#composer_open_substatuses`: today
 * `agent_repl_fault · turn_died` alone (owner ruling, 2026-10-06), whose fault
 * the next prompt ends. SUBSTATUS is the substatus arm the footer drew, in the generated
 * spelling, or undefined for an arm with none.
 */
export function composerClosedFor(arm: string, substatus?: string): boolean {
  if (!COMPOSER_CLOSED_COLORS.includes(footerStatusColor(arm))) return false;
  const open = COMPOSER_OPEN_SUBSTATUSES[protoArmName(arm)] ?? [];
  return substatus === undefined || !open.includes(protoArmName(substatus));
}

/** The color a `TopbarConnectivity` link state paints its dot. */
export function topbarConnectivityColor(arm: string): Color {
  return lookup(TOPBAR_CONNECTIVITY, arm, "render-colors.json#topbar_connectivity");
}

/**
 * A received `TopbarConnectivity.tone`, validated against the closed set.
 *
 * The tone arrives as a STRING on the wire rather than as an arm, so it is the
 * one place a color is not already typed by the schema — and topbar.proto's
 * own comment still lists a "teal" that no producer may emit. The file is
 * authoritative, so a tone outside it is refused here rather than reaching a
 * `.tone-teal` rule that does not exist.
 */
export function topbarTone(tone: string): Color {
  if (!TOPBAR_TONES.includes(tone)) {
    throw new MalformedView(
      "TopbarConnectivity.tone",
      `tone '${tone}' is not one of render-colors.json#topbar_tones (${TOPBAR_TONES.join(", ")})`,
    );
  }
  return tone as Color;
}

/**
 * The glyph NAME a merge arm reports itself with.
 *
 * Every merge arm draws the shared NAME "merge" (owner ruling 2026-10-13)
 * but an active merge, which draws "exchange"; its ink and its motion say
 * which arm it is, and which character or CSS shape draws it is the
 * surface's own business.
 */
export function mergeGlyph(arm: string): string {
  const name = MERGE_GLYPHS[protoArmName(arm)];
  if (name === undefined) {
    throw new MalformedView(
      "render-colors.json#merge_glyphs",
      `arm '${arm}' has no glyph; a merge state without one cannot report itself`,
    );
  }
  return name;
}

/**
 * The glyph NAME a gate arm (a pending permission or question) reports itself
 * with, or undefined for an arm that is no gate.
 *
 * Unlike `mergeGlyph`, absence is an answer rather than a breach: every arm
 * is asked, and only the gates the shared vocabulary names have a glyph.
 */
export function gateGlyph(arm: string): string | undefined {
  return GATE_GLYPHS[protoArmName(arm)];
}

/**
 * The INK a status arm's drawn mark takes where it differs from the arm's own
 * color (`render-colors.json#glyph_inks`, owner ruling 2026-10-13), or
 * undefined for an arm whose mark is inked in its own color. The arm's color
 * stays the WORKSPACE's status (the row's name); the ink is the mark's alone:
 * a failed merge is a green workspace with a red merge glyph, a compacting
 * turn a red workspace with an orange dot.
 */
export function glyphInk(arm: string): string | undefined {
  return GLYPH_INKS[protoArmName(arm)];
}

/**
 * The ink every merge indicator of a row takes, and the motion the merge's
 * breath takes, while the merge queue holding the row's merge is paused
 * (`render-colors.json#paused_merge_mark`, `frontend.v1.RosterRowMergePaused`,
 * owner ruling 2026-10-14). Which marks are merge indicators is
 * `tones.rosterRowMark`'s to apply; the values are the file's.
 */
export function pausedMergeMark(): { ink: string; motion: string } {
  return { ink: PAUSED_MERGE_MARK.ink, motion: PAUSED_MERGE_MARK.motion };
}

/**
 * Whether a one-shot's glyph replaces the status mark on ARM
 * (`render-colors.json#one_shot_glyph_arms`, owner ruling 2026-10-13): only
 * while the one-shot works, never on any other arm.
 */
export function oneShotGlyphArm(arm: string): boolean {
  return ONE_SHOT_GLYPH_ARMS.includes(protoArmName(arm));
}

/**
 * The color a failure card takes from the SIDE it landed on.
 *
 * Card color IS state color, from this one table, so a user cannot see a
 * purple workspace explained by a blue card. `client_local` — the six arms
 * this frontend mints — is blue, the same as `machinery`: both mean the route
 * to a working session is broken and neither is the vendor's doing.
 */
export function failureSideColor(side: FailureSide): Color {
  const color = FAILURE_SIDES[side];
  if (color === undefined) {
    throw new MalformedView("render-colors.json#failure_sides", `side '${side}' has no color`);
  }
  return color;
}

/**
 * The color a feed subagent bubble's head dot takes: STATE is `live`, or the
 * settled outcome arm (generated spelling). `none` is drawn hollow.
 */
export function feedSubagentDotColor(state: string): Color {
  return lookup(FEED_SUBAGENT_DOT, state, "render-colors.json#feed_subagent_dot");
}

/** The same for a detached shell bubble's head dot. */
export function feedShellDotColor(state: string): Color {
  return lookup(FEED_SHELL_DOT, state, "render-colors.json#feed_shell_dot");
}

/**
 * The color an outcome marker's FAMILY paints its glyph and left edge with
 * (`frontend.v1.FeedOutcomeMarker.family`, generated spelling): `none` for
 * the neutral family, which the stylesheet draws grey.
 */
export function feedOutcomeMarkerColor(family: string): Color {
  return lookup(FEED_OUTCOME_MARKER, family, "render-colors.json#feed_outcome_marker");
}

/**
 * The glyph NAME an outcome marker's family draws ("stop", "diamond",
 * "cross"); which character draws it is the surface's own business.
 */
export function feedOutcomeMarkerGlyph(family: string): string {
  const name = FEED_OUTCOME_MARKER_GLYPHS[protoArmName(family)];
  if (name === undefined) {
    throw new MalformedView(
      "render-colors.json#feed_outcome_marker_glyphs",
      `family '${family}' has no glyph; a marker without one cannot report itself`,
    );
  }
  return name;
}

const PAINT_SYNTAX: readonly string[] = paintClasses.syntax;
const PAINT_ANSI: readonly string[] = paintClasses.ansi;
/** The closed inventory of `paint_class` names, both families. */
export const PAINT_CLASS_NAMES: readonly string[] = [...PAINT_SYNTAX, ...PAINT_ANSI];

/**
 * The CSS class for a span's `paint_class`, or null for plain text.
 *
 * THE EMPTY STRING MEANS PLAIN and is the only value with that meaning, so
 * there is exactly one spelling of unstyled text on the wire.
 *
 * AN UNKNOWN CLASS IS UNSTYLED TEXT, NEVER AN ERROR — the one place in this
 * renderer where an unfamiliar value does not throw, and deliberately so. The
 * text is always the substance and the class is always decoration: a client
 * that has not caught up with a newly added class must still draw the span,
 * because dropping it or throwing would lose output the user needs to read
 * over a styling detail they do not. It is logged at warn so the drift is
 * still visible to whoever debugs it.
 */
export function paintClass(name: string): string | null {
  if (name === "") return null;
  if (PAINT_CLASS_NAMES.includes(name)) return `paint-${name}`;
  log.warn("paint class '{name}' is not in the shared inventory; drawing the span unstyled", {
    operation: "vocab.unknown-paint-class",
    context: { paint_class: name },
    dedupKey: `vocab.paint-class:${name}`,
  }, { name });
  return null;
}

function lookup(table: Readonly<Record<string, Color>>, arm: string, where: string): Color {
  const color = table[protoArmName(arm)];
  if (color === undefined) {
    throw new MalformedView(where, `arm '${arm}' has no color in the shared vocabulary`);
  }
  return color;
}
