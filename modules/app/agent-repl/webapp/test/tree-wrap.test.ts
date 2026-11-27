// The page's tree-wrap setting: the column count the topbar view states and the
// bubble bodies read.
import { afterEach, describe, expect, it } from "vitest";
import { onTreeWrapColumnsChanged, setTreeWrapColumns, treeWrapColumns } from "../src/tree-wrap.js";

afterEach(() => setTreeWrapColumns(null));

describe("the tree-wrap setting", () => {
  it("is none until the topbar states one", () => {
    expect(treeWrapColumns()).toBeNull();
  });

  it("holds the columns the topbar stated", () => {
    setTreeWrapColumns(40);
    expect(treeWrapColumns()).toBe(40);
  });

  it("goes back to none when the topbar states none", () => {
    setTreeWrapColumns(40);
    setTreeWrapColumns(null);
    expect(treeWrapColumns()).toBeNull();
  });

  it("tells a listener each time the setting moves", () => {
    const seen: Array<number | null> = [];
    const stop = onTreeWrapColumnsChanged(() => seen.push(treeWrapColumns()));
    setTreeWrapColumns(40);
    setTreeWrapColumns(60);
    setTreeWrapColumns(null);
    stop();
    expect(seen).toEqual([40, 60, null]);
  });

  it("tells nobody when the same setting is stated again", () => {
    let told = 0;
    setTreeWrapColumns(40);
    const stop = onTreeWrapColumnsChanged(() => told++);
    setTreeWrapColumns(40);
    stop();
    expect(told).toBe(0);
  });

  it("stops telling a listener that stopped", () => {
    let told = 0;
    const stop = onTreeWrapColumnsChanged(() => told++);
    stop();
    setTreeWrapColumns(40);
    expect(told).toBe(0);
  });

  it.each([0, -3, 4.5, Number.NaN])("refuses %s columns loudly and keeps the setting", (bad) => {
    setTreeWrapColumns(40);
    expect(() => setTreeWrapColumns(bad)).toThrow(/positive whole number/);
    expect(treeWrapColumns()).toBe(40);
  });
});
