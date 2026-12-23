/**
 * convert/model-catalog.ts — which row of the vendor's model catalog a model
 * name denotes.
 *
 * A CATALOG ROW ANSWERS TO TWO NAMES. Its `model.name` is the vendor's
 * selectable value (an alias such as `opus`), and its stated resolved model
 * is the id that alias runs as (`claude-opus-5-5`), the name the vendor
 * reports as the model in effect and a transcript records. Either names the
 * same row, so every lookup of a model in the catalog goes through
 * `catalogOption`, never a hand-rolled match on one of the two.
 *
 * A converter does no I/O: `engine/session.ts` owns the catalog.
 */
import type { conversationv1 } from "../proto.js";

/** The row of CATALOG that NAME denotes, by its value or its resolved model; undefined when none does. */
export function catalogOption(
  catalog: readonly conversationv1.ModelOption[],
  name: string,
): conversationv1.ModelOption | undefined {
  return catalog.find(
    (option) => option.model?.name === name || option.capabilities?.resolvedModel?.name === name,
  );
}
