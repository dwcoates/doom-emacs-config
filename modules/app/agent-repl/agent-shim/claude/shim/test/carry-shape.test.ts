/**
 * The shape of the state two shims exchange (scripts/carry-shape.mjs): what
 * changes it, what does not, and what it refuses to carry at all.
 */
import { writeFileSync } from "node:fs";
import path from "node:path";
import ts from "typescript";
import { describe, expect, it } from "vitest";
import { expandType } from "../scripts/carry-shape.mjs";
import { testTempDir } from "./temp-dir.js";

const OPTIONS: ts.CompilerOptions = { strict: true, target: ts.ScriptTarget.ES2022, module: ts.ModuleKind.ESNext, types: [] };

/** The expansion of `Carry` as SOURCE declares it. */
function shapeOf(source: string): string {
  const file = path.join(testTempDir("carry-shape-"), "carry.ts");
  writeFileSync(file, source);
  return expandType(file, "Carry", OPTIONS);
}

const BASE_SOURCE = "export interface Carry { readonly turn: { id: string } | undefined; kinds: Set<string> }";

describe("a change of the type changes the shape", () => {
  it.each([
    { name: "a field added", source: "export interface Carry { turn: { id: string } | undefined; kinds: Set<string>; more: number }" },
    { name: "a field dropped", source: "export interface Carry { turn: { id: string } | undefined }" },
    { name: "a field renamed", source: "export interface Carry { turns: { id: string } | undefined; kinds: Set<string> }" },
    { name: "a nested field retyped", source: "export interface Carry { turn: { id: number } | undefined; kinds: Set<string> }" },
    { name: "a field made optional", source: "export interface Carry { turn?: { id: string } | undefined; kinds: Set<string> }" },
    { name: "a collection's element retyped", source: "export interface Carry { turn: { id: string } | undefined; kinds: Set<number> }" },
  ])("$name", ({ source }) => {
    expect(shapeOf(source)).not.toBe(shapeOf(BASE_SOURCE));
  });

  it("an enum's member renumbered", () => {
    const of = (value: number): string => shapeOf(`enum Kind { A = 0, B = ${value} } export interface Carry { kind: Kind }`);
    expect(of(1)).not.toBe(of(2));
  });
});

describe("what leaves the shape alone", () => {
  it.each([
    { name: "a type's name", source: "interface Turn { id: string } export interface Carry { turn: Turn | undefined; kinds: Set<string> }" },
    { name: "the order of the fields", source: "export interface Carry { kinds: Set<string>; turn: { id: string } | undefined }" },
    { name: "read-only marks", source: "export interface Carry { turn: { readonly id: string } | undefined; readonly kinds: ReadonlySet<string> }" },
    { name: "an alias of the standard library", source: "export interface Carry extends Omit<{ turn: { id: string } | undefined; kinds: Set<string>; dropped: 1 }, 'dropped'> {}" },
  ])("$name", ({ source }) => {
    expect(shapeOf(source)).toBe(shapeOf(BASE_SOURCE));
  });
});

it("ends on a type that names itself", () => {
  expect(shapeOf("export interface Carry { next: Carry | undefined }")).toBe("#0\n#0={next:#0|undefined}");
});

describe("what cannot be carried fails the build, naming the field", () => {
  it.each([
    { name: "a function", source: "export interface Carry { done: { resolve: () => void } }", says: "Carry.done.resolve is a function" },
    { name: "a class instance", source: "class Box { x = 1 } export interface Carry { box: Box }", says: "Carry.box is an instance of class Box" },
  ])("$name", ({ source, says }) => {
    expect(() => shapeOf(source)).toThrow(says);
  });

  it("a type the file does not export", () => {
    expect(() => shapeOf("export interface Other { a: 1 }")).toThrow("exports no Carry");
  });
});
