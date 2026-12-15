import { describe, expect, it } from "vitest";
import stylesheet from "../../src/styles.css?raw";

const RING_RULE = /#ws-sidebar \.sb-subsection\.sb-space-ring\[data-space-kind="one-shots"\]::after \{ outline-color: ([^;]+); \}/;

describe("the one-shots space's ring", () => {
  it("is drawn in the red status's color, never the muted grey", () => {
    expect(RING_RULE.exec(stylesheet)?.[1]).toBe("var(--err)");
  });

  it("takes the red from the same token a working workspace's mark wears", () => {
    expect(stylesheet).toContain(".st.tone-red { color: var(--err); }");
  });
});
