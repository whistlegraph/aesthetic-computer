import test from "node:test";
import assert from "node:assert/strict";
import { projectPixelFrame } from "../system/public/aesthetic.computer/lib/pixel-frame.mjs";

test("a fluid frame uses a square integer device-pixel grid at boot and browser zoom", () => {
  for (const dpr of [1, 1.25, 1.5, 2, 2.625, 3]) {
    for (const density of [0.5, 1, 1.5, 2, 8]) {
      for (const [w, h] of [[1001, 701], [1159, 829], [393, 852]]) {
        const f = projectPixelFrame(w, h, dpr, density, 0);
        const step = Math.max(1, Math.round(density * dpr));
        assert.equal(Math.round(f.projectedWidth * dpr), f.width * step);
        assert.equal(Math.round(f.projectedHeight * dpr), f.height * step);
        assert.ok(Math.round(w * dpr) - f.width * step < step);
        assert.ok(Math.round(h * dpr) - f.height * step < step);
        assert.equal(f.subdivisions, step / dpr);
      }
    }
  }
});

test("fixed pieces fit both axes with one scale, including a gap and undersized windows", () => {
  const fit = projectPixelFrame(659, 501, 1, 1.5, 8, 320, 240);
  assert.deepEqual([fit.projectedWidth, fit.projectedHeight], [640, 480]);
  const small = projectPixelFrame(250, 180, 1, 1.5, 0, 320, 240);
  assert.deepEqual([small.projectedWidth, small.projectedHeight], [160, 120]);
});
