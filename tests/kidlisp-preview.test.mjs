import assert from "node:assert/strict";
import { test } from "node:test";
import { createKidLispScreen } from "../system/public/aesthetic.computer/lib/kidlisp-screen.mjs";

test("a preview advances frame arithmetic and preserves the piece's drawing between frames", async () => {
  const preview = await createKidLispScreen("black\n(ink lime)\n(box (* frame 2) h/2 1 1)", {
    width: 32, height: 18, logical: 32,
  });
  const pixel = (frame, x) => [...frame.slice((9 * 32 + x) * 4, (9 * 32 + x) * 4 + 3)];
  const green = [0, 255, 0];
  preview.sim();
  const first = preview.step();
  assert.deepEqual(pixel(first, 2), green);
  assert.deepEqual(pixel(first, 4), [0, 0, 0]);

  preview.sim();
  const next = preview.step(new Uint8ClampedArray(first.length));
  assert.deepEqual(pixel(next, 2), green);
  assert.deepEqual(pixel(next, 4), green);
});
