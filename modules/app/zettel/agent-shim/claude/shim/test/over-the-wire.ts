/**
 * VALUE as the shim that takes a session over reads it: through the codec a
 * carry is written with (src/engine/carry.ts), so nothing the two would share
 * in one process is shared here.
 */
import v8 from "node:v8";

export function overTheWire<T>(value: T): T {
  return v8.deserialize(v8.serialize(value)) as T;
}
