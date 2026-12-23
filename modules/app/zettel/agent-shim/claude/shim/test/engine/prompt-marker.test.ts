import { describe, expect, it } from "vitest";

import { isKeepalivePrompt, KEEPALIVE_PROMPT_MARKER } from "../../src/engine/keepalive.js";
import { isNetworkResumePrompt, NETWORK_RESUME_MARKER } from "../../src/engine/network-resume-prompt.js";
import { promptMarkerKind } from "../../src/engine/prompt-marker.js";
import { isVendorErrorRetryPrompt, VENDOR_ERROR_RETRY_MARKER } from "../../src/engine/vendor-error-retry-prompt.js";

describe("the marker opening a prompt the shim wrote", () => {
  it.each([
    ["the keep-alive's", KEEPALIVE_PROMPT_MARKER, "keepalive"],
    ["the network resume's", NETWORK_RESUME_MARKER, "network-resume"],
    ["the vendor error retry's", VENDOR_ERROR_RETRY_MARKER, "vendor-error-retry"],
    ["one written under another product name", "<!--earlier-name:keepalive-->\n.", "keepalive"],
    ["one past the start of the text", " <!--zettel:keepalive-->", undefined],
    ["one naming no product", "<!--:keepalive-->", undefined],
    ["an ordinary comment", "<!-- a note -->", undefined],
  ])("reads %s kind", (_name, text, kind) => {
    expect(promptMarkerKind(text)).toBe(kind);
  });

  it.each([
    ["a keep-alive", isKeepalivePrompt, "keepalive"],
    ["a network resume", isNetworkResumePrompt, "network-resume"],
    ["a vendor error retry", isVendorErrorRetryPrompt, "vendor-error-retry"],
  ])("still recognizes %s stored under another product name", (_name, recognizes, kind) => {
    expect(recognizes(`<!--earlier-name:${kind}-->\nwords`)).toBe(true);
  });
});
