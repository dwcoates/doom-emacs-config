/**
 * The marker that opens a prompt the shim wrote itself: `<!--NAME:KIND-->`,
 * NAME the product that wrote it and KIND what the prompt is.
 *
 * A transcript outlives the name of the product that wrote it, so a stored
 * prompt is classified by its KIND alone, whatever NAME it carries.
 */

const MARKER = /^<!--[a-z][a-z-]*:([a-z][a-z-]*)-->/;

/** The kind of the marker TEXT begins with, or undefined when it begins with none. */
export function promptMarkerKind(text: string): string | undefined {
  return MARKER.exec(text)?.[1];
}
