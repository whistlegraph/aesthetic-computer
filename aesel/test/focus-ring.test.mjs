import test from "node:test";
import assert from "node:assert/strict";
import { clickAt, focusKey, focusTargets } from "../src/focus-ring.mjs";
import { headerAction } from "../src/render.mjs";

// A screen of three things: two on the last row, one in the top corner.
const hit = (x, y) => y === 10 && x >= 2 && x <= 9 ? "profile" : y === 10 && x >= 14 && x <= 20 ? "model" : y === 2 && x >= 30 ? "messages" : y === 5 ? "open:link" : "";

test("the ring holds each thing once, the bottom line first, and leaves the transcript out", () => {
  const targets = focusTargets(hit, 40, 10);
  assert.deepEqual(targets.map((t) => t.action), ["profile", "model", "messages"]);
  assert.deepEqual(targets[0], { action: "profile", x: 3, y: 10 });
});

test("Tab opens and walks, arrows walk, Enter presses, Esc leaves, a letter goes on to the prompt", () => {
  const find = () => focusTargets(hit, 40, 10);
  let step = focusKey(null, "a", find);
  assert.deepEqual(step, { ring: null, handled: false });
  step = focusKey(null, "\t", find);
  assert.equal(step.ring.index, 0);
  step = focusKey(step.ring, "\t", find);
  step = focusKey(step.ring, "\x1b[C", find);
  assert.equal(step.ring.targets[step.ring.index].action, "messages");
  step = focusKey(step.ring, "\x1b[C", find);
  assert.equal(step.ring.index, 0);
  step = focusKey(step.ring, "\x1b[Z", find);
  assert.equal(step.ring.index, 2);
  const pressed = focusKey(step.ring, "\r", find);
  assert.equal(pressed.ring, null);
  assert.equal(pressed.press.action, "messages");
  assert.equal(clickAt(pressed.press), "\x1b[<0;31;2M\x1b[<0;31;2m");
  assert.deepEqual(focusKey(step.ring, "\x1b", find), { ring: null, handled: true });
  assert.deepEqual(focusKey(step.ring, "x", find), { ring: null, handled: false });
  assert.equal(focusKey(null, "\x1b[Z", find).ring.index, 2);
  assert.deepEqual(focusKey(null, "\t", () => []), { ring: null, handled: true });
});

test("on the real screen the ring reaches the handle", () => {
  const state = { account: "@jeffrey", model: "m", providerSettings: { backend: "aesthetic" }, entries: [], workspace: "/tmp", input: "" };
  const targets = focusTargets((x, y) => headerAction(state, 120, 33, x, y), 120, 33);
  assert.ok(targets.some((t) => t.action === "profile"));
});
