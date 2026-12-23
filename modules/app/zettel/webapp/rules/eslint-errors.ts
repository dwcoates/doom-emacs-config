/**
 * THE WEBAPP'S ESLINT RUN, as the rule suite reads it: every file the lint
 * script (`npm run lint`, `eslint .`) covers, under the package's own flat
 * config, reduced to the error lines a failure names.
 */
import { ESLint } from "eslint";
import { webappRoot } from "./files-under.js";

/** What `eslintErrors` reads of one file's result (a subset of `ESLint.LintResult`). */
export type LintedFile = Pick<ESLint.LintResult, "filePath" | "messages">;

/** One line per error-severity message, `file:line:col rule: text`, paths relative to ROOT. Warnings are not errors. */
export function errorLines(results: readonly LintedFile[], root: string): string[] {
  const lines: string[] = [];
  for (const { filePath, messages } of results) {
    const file = filePath.startsWith(`${root}/`) ? filePath.slice(root.length + 1) : filePath;
    for (const m of messages) {
      if (m.severity === 2) lines.push(`${file}:${m.line}:${m.column} ${m.ruleId ?? "parse error"}: ${m.message}`);
    }
  }
  return lines;
}

/** Whether the webapp's eslint config ignores PATH, relative to the package root. */
export function webappEslintIgnores(path: string): Promise<boolean> {
  return new ESLint({ cwd: webappRoot }).isPathIgnored(path);
}

/** Lint the whole webapp exactly as `npm run lint` does and return its error lines. */
export async function webappEslintErrors(): Promise<string[]> {
  const eslint = new ESLint({ cwd: webappRoot });
  return errorLines(await eslint.lintFiles(["."]), webappRoot);
}
