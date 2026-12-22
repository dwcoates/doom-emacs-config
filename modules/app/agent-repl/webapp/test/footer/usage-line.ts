/**
 * The account's usage as a fixture: its figures, or unobserved, spelled from
 * what a test has on hand, and where each status's activity message holds it.
 */

/** What a fixture knows about the account's usage. */
export interface UsageFixture {
  /** The figures; absent for an account never observed. */
  usage?: unknown;
}

/** The usage line carrying FIXTURE's figures, or the unobserved arm when it names none. */
export function usageLine(fixture: UsageFixture = {}): { line: { case: string; value: unknown } } {
  if (fixture.usage !== undefined) return { line: { case: "figures", value: fixture.usage } };
  return { line: { case: "unobserved", value: {} } };
}

/** The statuses showing the workspace's activity sentence, or the usage with none set. */
export const SETTLED_ARMS: readonly string[] = ["idle", "interrupted", "merged", "background", "turnFailed"];

/** The statuses whose line is one of several, the usage among them. */
const LINE_ARMS: readonly string[] = ["working", "waiting", "merging"];

/** The statuses that show the usage and nothing else. */
const USAGE_ARMS: readonly string[] = ["permission", "question", "starting", "updating", "loading"];

/** Every status that can show the usage. */
export const USAGE_BEARING_ARMS: readonly string[] = [...SETTLED_ARMS, ...LINE_ARMS, ...USAGE_ARMS];

/** STATUSCASE's activity message showing the usage; a status that never does is refused. */
export function usageActivity(statusCase: string, fixture: UsageFixture = {}): Record<string, unknown> {
  const usage = usageLine(fixture);
  if (SETTLED_ARMS.includes(statusCase)) return { source: { case: "usage", value: usage } };
  if (LINE_ARMS.includes(statusCase)) return { line: { case: "usage", value: usage } };
  if (USAGE_ARMS.includes(statusCase)) return usage;
  throw new Error(`no fixture: the ${statusCase} status never shows the usage`);
}
