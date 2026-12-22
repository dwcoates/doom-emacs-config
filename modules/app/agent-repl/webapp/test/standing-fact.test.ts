import { describe, expect, it } from "vitest";

import { createStandingFact } from "../src/standing-fact.js";

describe("createStandingFact", () => {
  it("stands at the initial fact before any is stated", () => {
    expect(createStandingFact("first").current()).toBe("first");
  });

  it("stands at the fact last stated", () => {
    const fact = createStandingFact<string | null>(null);
    fact.set("stated");
    expect(fact.current()).toBe("stated");
  });

  it("tells a listener after the fact has changed, so it reads the new one", () => {
    // Arrange
    const fact = createStandingFact(1);
    const read: number[] = [];
    fact.subscribe(() => read.push(fact.current()));
    // Act
    fact.set(2);
    // Assert
    expect(read).toEqual([2]);
  });

  it("tells a listener of a fact stated twice both times", () => {
    // Arrange
    const fact = createStandingFact(1);
    let told = 0;
    fact.subscribe(() => (told += 1));
    // Act
    fact.set(1);
    fact.set(1);
    // Assert
    expect(told).toBe(2);
  });

  it("tells an unsubscribed listener nothing", () => {
    // Arrange
    const fact = createStandingFact(1);
    let told = 0;
    const unsubscribe = fact.subscribe(() => (told += 1));
    // Act
    unsubscribe();
    fact.set(2);
    // Assert
    expect(told).toBe(0);
  });
});
