/**
 * THE WEBHOST'S SHAPE (`src/host/host.ts`): the chrome view's log level is
 * applied through `LevelWindow.apply`.
 */
import { describe, expect, it } from "vitest";
import { levelApplyShapeOf } from "./level-apply-shape.js";

describe("the webhost's log level", () => {
  it("is applied through LevelWindow.apply, never opened or closed by hand", () => {
    // Act
    const shape = levelApplyShapeOf("host/host.ts");

    // Assert
    expect(shape).toEqual({ applies: true, handRolls: false });
  });
});
