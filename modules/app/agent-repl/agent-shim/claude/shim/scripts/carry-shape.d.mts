// scripts/carry-shape.d.mts — the types of carry-shape.mjs, for the TypeScript
// suite that reads it (test/carry-shape.test.ts).
import type { CompilerOptions } from "typescript";

/** Expand the exported type `name` of `file`, one line per distinct object type. */
export function expandType(file: string, name: string, options: CompilerOptions): string;

/** The hash of the state's shape this build bakes in. */
export function carryShape(): string;
