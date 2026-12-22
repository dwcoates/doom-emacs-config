// scripts/carry-shape.mjs — the shape of the state a shim build hands to the
// shim that replaces it (src/engine/carry.ts, `SessionCarry`).
//
// THE TYPE IS EXPANDED STRUCTURALLY, down to its primitives, and hashed. A
// field added, dropped, renamed or retyped anywhere below `SessionCarry`, a
// protobuf message's included, is a new shape, and a build never reads a carry
// of another shape. Hashing the type rather than the sources is what lets an
// ordinary deploy, whose sources differ everywhere else, keep the shape and
// replace its shims under live work.
//
// A TYPE FROM A PACKAGE STOPS AT ITS NAME. The agent SDK's version is in the
// hash, and the running child is driven through it either way.
//
// WHAT CANNOT BE CARRIED FAILS THE BUILD: a function or a class instance, which
// structured serialization drops or strips.
import { createHash } from "node:crypto";
import { readFileSync } from "node:fs";
import path from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import ts from "typescript";

const root = path.dirname(path.dirname(fileURLToPath(import.meta.url)));
const CARRY = path.join(root, "src/engine/carry.ts");

/** The builtins structured serialization keeps, stated by name and type arguments. */
const KEPT_BUILTINS = new Map([
  ["Map", "Map"],
  ["ReadonlyMap", "Map"],
  ["Set", "Set"],
  ["ReadonlySet", "Set"],
  ["Date", "Date"],
  ["Uint8Array", "Uint8Array"],
  ["Buffer", "Uint8Array"],
]);

/**
 * The package SYMBOL is declared in, or undefined for a type to expand: one of
 * ours, a protobuf message's base, an alias of the standard library, or a type
 * no one named, which is reached only through one of those.
 */
function packageOf(symbol) {
  if (symbol !== undefined && (symbol.flags & ts.SymbolFlags.TypeLiteral) !== 0) return undefined;
  const file = symbol?.declarations?.[0]?.getSourceFile().fileName ?? "";
  const at = file.lastIndexOf("/node_modules/");
  if (at < 0) return undefined;
  const parts = file.slice(at + "/node_modules/".length).split("/");
  const name = parts[0].startsWith("@") ? `${parts[0]}/${parts[1]}` : parts[0];
  if (name === "@bufbuild/protobuf" && symbol.name === "Message") return undefined;
  // `Omit` and its like only spell a type of ours; the builtins are types.
  if (name === "typescript" && (symbol.flags & ts.SymbolFlags.TypeAlias) !== 0) return undefined;
  return name;
}

/** Expand the exported type NAME of FILE, one line per distinct object type. */
export function expandType(file, name, options) {
  const program = ts.createProgram([file], options);
  const checker = program.getTypeChecker();
  const source = program.getSourceFile(file);
  if (source === undefined) throw new Error(`carry shape: ${file} is not a source of the program`);
  const exported = checker.getExportsOfModule(checker.getSymbolAtLocation(source)).find((symbol) => symbol.name === name);
  if (exported === undefined) throw new Error(`carry shape: ${file} exports no ${name}`);
  const lines = [];
  const seen = new Map();

  const visitObject = (type, at) => {
    const known = seen.get(type);
    if (known !== undefined) return `#${known}`;
    const id = seen.size;
    seen.set(type, id);
    if (type.getCallSignatures().length > 0 || type.getConstructSignatures().length > 0) {
      throw new Error(`carry shape: ${at} is a function, which no carry keeps`);
    }
    const line = lines.push("") - 1;
    const fields = checker
      .getPropertiesOfType(type)
      .map((property) => {
        const optional = (property.flags & ts.SymbolFlags.Optional) !== 0 ? "?" : "";
        return `${property.name}${optional}:${visit(checker.getTypeOfSymbolAtLocation(property, source), `${at}.${property.name}`)}`;
      })
      .sort();
    for (const index of checker.getIndexInfosOfType(type)) {
      fields.push(`[${checker.typeToString(index.keyType)}]:${visit(index.type, `${at}[]`)}`);
    }
    lines[line] = `#${id}={${fields.join(";")}}`;
    return `#${id}`;
  };

  const visit = (type, at) => {
    // BEFORE A UNION IS TAKEN APART: a package's own alias may name itself.
    const aliasedIn = packageOf(type.aliasSymbol);
    if (aliasedIn !== undefined) return `${aliasedIn}:${checker.typeToString(type)}`;
    if (type.isUnion() && (type.flags & ts.TypeFlags.EnumLiteral) === 0) {
      return type.types.map((member) => visit(member, at)).sort().join("|");
    }
    if ((type.flags & ts.TypeFlags.EnumLike) !== 0) {
      const members = type.isUnion() ? type.types : [type];
      return `enum(${members.map((member) => `${member.symbol.name}=${String(member.value)}`).join(",")})`;
    }
    if ((type.flags & (ts.TypeFlags.Object | ts.TypeFlags.Intersection)) === 0) return checker.typeToString(type);
    if (checker.isArrayType(type) || checker.isTupleType(type)) {
      return `[${checker.getTypeArguments(type).map((element) => visit(element, `${at}[]`)).join(",")}]`;
    }
    const from = packageOf(type.symbol);
    if (from !== undefined) {
      const kept = KEPT_BUILTINS.get(type.symbol.name);
      if (kept === undefined) return `${from}:${checker.typeToString(type)}`;
      if (kept === "Uint8Array" || kept === "Date") return kept;
      return `${kept}<${checker.getTypeArguments(type).map((argument) => visit(argument, `${at}<>`)).join(",")}>`;
    }
    if (type.isClass() || (type.symbol !== undefined && (type.symbol.flags & ts.SymbolFlags.Class) !== 0)) {
      throw new Error(`carry shape: ${at} is an instance of class ${type.symbol.name}, which no carry keeps`);
    }
    return visitObject(type, at);
  };

  const top = visit(checker.getDeclaredTypeOfSymbol(exported), name);
  return [top, ...lines].join("\n");
}

/** The compiler options this package's sources are checked with. */
function packageOptions() {
  const config = ts.readConfigFile(path.join(root, "tsconfig.json"), ts.sys.readFile);
  return ts.parseJsonConfigFileContent(config.config, ts.sys, root).options;
}

/** This build's shape: the hash of the expanded carry, its hand-kept meaning and the agent SDK it drives the child with. */
export function carryShape() {
  const meaning = /export const CARRY_MEANING = (\d+);/.exec(readFileSync(CARRY, "utf8"))?.[1];
  if (meaning === undefined) throw new Error("carry shape: src/engine/carry.ts declares no CARRY_MEANING");
  const sdk = JSON.parse(readFileSync(path.join(root, "node_modules/@anthropic-ai/claude-agent-sdk/package.json"), "utf8")).version;
  const expanded = expandType(CARRY, "SessionCarry", packageOptions());
  return createHash("sha256").update(`${meaning}\n${sdk}\n${expanded}`).digest("hex");
}

if (process.argv[1] !== undefined && import.meta.url === pathToFileURL(process.argv[1]).href) {
  process.stdout.write(process.argv.includes("--expanded") ? `${expandType(CARRY, "SessionCarry", packageOptions())}\n` : `${carryShape()}\n`);
}
