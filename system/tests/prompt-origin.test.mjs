import assert from "node:assert/strict";
import test from "node:test";
import { Prompt } from "../public/aesthetic.computer/lib/type.mjs";

const font = { blockWidth: 6, blockHeight: 9 };

// The prompt line starts at (left, top). The iOS app's safe-area nudge raises
// `top` to clear the status bar, and must move the line down, never across.
test("a prompt's left is its x and its top is its y", () => {
  const prompt = new Prompt(6, 10, "char", 48, 0, font);
  prompt.mapTo("hi");
  prompt.snapTo("hi");
  assert.deepEqual(prompt.pos({ x: 0, y: 0 }), { x: 6, y: 10, w: 6, h: 9 });
  prompt.top += 20;
  assert.deepEqual(prompt.pos({ x: 0, y: 0 }), { x: 6, y: 30, w: 6, h: 9 });
  assert.equal(prompt.pos().x, 6 + 2 * 6);
  assert.equal(prompt.pos().y, 30);
});
