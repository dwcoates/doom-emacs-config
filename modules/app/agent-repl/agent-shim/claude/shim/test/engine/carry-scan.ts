/**
 * What a session's stateful owners hold, read off their source, against what
 * each one's `carry` hands over (src/engine/carry.ts).
 *
 * The compiler checks that a carried field is read back; nothing but this can
 * see a field that was never carried at all. So every place an owner can keep
 * state in is found here, and the suite names what becomes of each.
 */
import ts from "typescript";

/** One owner's state: every name it keeps something under, and the ones its `carry` reads. */
export interface OwnerState {
  readonly held: readonly string[];
  readonly carried: readonly string[];
}

/** Whether a constant initialized so still holds state: a collection, or an object with some of its own. */
function holdsState(initializer: ts.Expression | undefined): boolean {
  if (initializer === undefined) return false;
  return ts.isNewExpression(initializer) || ts.isArrayLiteralExpression(initializer) || ts.isCallExpression(initializer);
}

function identifiersUnder(node: ts.Node): string[] {
  const names: string[] = [];
  const visit = (at: ts.Node): void => {
    if (ts.isIdentifier(at) || ts.isPrivateIdentifier(at)) names.push(at.text);
    ts.forEachChild(at, visit);
  };
  visit(node);
  return names;
}

function nameOf(node: { readonly name?: ts.Node }): string {
  const name = node.name;
  return name !== undefined && (ts.isIdentifier(name) || ts.isPrivateIdentifier(name)) ? name.text : "";
}

function classState(owner: ts.ClassDeclaration): OwnerState {
  const held: string[] = [];
  let carried: string[] = [];
  for (const member of owner.members) {
    if (ts.isPropertyDeclaration(member)) {
      const fixed = member.modifiers?.some((modifier) => modifier.kind === ts.SyntaxKind.ReadonlyKeyword || modifier.kind === ts.SyntaxKind.StaticKeyword) === true;
      if (!fixed || holdsState(member.initializer)) held.push(nameOf(member));
    }
    if (ts.isMethodDeclaration(member) && nameOf(member) === "carry") carried = identifiersUnder(member);
  }
  return { held, carried };
}

function closureState(owner: ts.FunctionDeclaration, carrier: string): OwnerState {
  const held: string[] = [];
  for (const statement of owner.body?.statements ?? []) {
    if (!ts.isVariableStatement(statement)) continue;
    const reassigned = (statement.declarationList.flags & ts.NodeFlags.Let) !== 0;
    for (const declaration of statement.declarationList.declarations) {
      if (reassigned || holdsState(declaration.initializer)) held.push(nameOf(declaration));
    }
  }
  const carried: string[] = [];
  const visit = (node: ts.Node): void => {
    const isCarrier =
      (ts.isFunctionDeclaration(node) || ts.isPropertyAssignment(node) || ts.isMethodDeclaration(node)) && nameOf(node) === carrier;
    if (isCarrier) carried.push(...identifiersUnder(node));
    else ts.forEachChild(node, visit);
  };
  if (owner.body !== undefined) visit(owner.body);
  return { held, carried };
}

/** The state OWNER, a class or a function of TEXT, holds; a function's is handed over by its CARRIER. */
export function ownerState(text: string, owner: string, carrier = "carry"): OwnerState {
  const source = ts.createSourceFile("owner.ts", text, ts.ScriptTarget.Latest, true);
  for (const statement of source.statements) {
    if (ts.isClassDeclaration(statement) && nameOf(statement) === owner) return classState(statement);
    if (ts.isFunctionDeclaration(statement) && nameOf(statement) === owner) return closureState(statement, carrier);
  }
  throw new Error(`carry scan: no top-level class or function ${owner}`);
}
