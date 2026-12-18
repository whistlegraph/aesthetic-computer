import assert from "node:assert/strict";
import test from "node:test";
import { noPaintLayout } from "../public/aesthetic.computer/lib/nopaint-buttons.mjs";

const coarse = { subdivisions: 2, coarsePointer: true };

test("the classic small desktop pair leaves room for a full AC painting", () => {
  const art = { width: 200, height: 160 };
  const { no, paint, bar, stage } = noPaintLayout({ width: 350, height: 195 }, art);
  assert.deepEqual(bar, { x: 0, y: 177, w: 350, h: 18 });
  assert.equal(no.w, paint.w);
  assert.equal(no.x, bar.w - paint.x - paint.w);
  assert.deepEqual(stage, { x: 64, y: 0, w: 221, h: 177 });
  assert.deepEqual(noPaintLayout({ width: 480, height: 320 }, art).stage,
    { x: 51, y: 0, w: 378, h: 302 });
});

test("a turn uses the larger fit, including for a panorama in landscape", () => {
  const portrait = { width: 197, height: 410 };
  const phone = noPaintLayout(portrait, null, coarse);
  assert.equal(phone.no.h, 49);
  assert.equal(phone.no.x, 0);
  assert.equal(phone.paint.x + phone.paint.w, portrait.width);
  assert.deepEqual(phone.stage, phone.surface);
  const landscape = { width: 410, height: 197 };
  const tall = noPaintLayout(landscape, portrait, coarse);
  assert.ok(tall.rail);
  assert.equal(tall.stage.h, landscape.height);
  assert.equal(tall.no.x, tall.surface.w);
  assert.equal(tall.no.x, tall.paint.x);
  const wide = noPaintLayout(landscape, { width: 480, height: 96 }, coarse);
  assert.ok(!wide.rail);
  assert.equal(wide.stage.w, landscape.width);
});

test("the canvas and hit targets remain disjoint at different densities", () => {
  for (const [width, height] of [[64, 50], [99, 195], [128, 132], [350, 195], [640, 360], [500, 640], [960, 540]]) {
    for (const subdivisions of [1, 1.5, 2, 4]) for (const coarsePointer of [false, true]) {
      for (const source of [null, { width: 200, height: 160 }, { width: 8, height: 2048 }]) {
        const { surface, stage, bar, no, paint, rail } = noPaintLayout(
          { width, height }, source, { subdivisions, coarsePointer });
        for (const b of [stage, surface, bar, no, paint]) {
          assert.ok([b.x, b.y, b.w, b.h].every(Number.isInteger));
          assert.ok(b.x >= 0 && b.y >= 0 && b.w > 0 && b.h > 0);
          assert.ok(b.x + b.w <= width && b.y + b.h <= height);
        }
        assert.equal(surface.w * surface.h + bar.w * bar.h, width * height);
        assert.ok(stage.x + stage.w <= surface.w && stage.y + stage.h <= surface.h);
        assert.ok(stage.w === surface.w || stage.h === surface.h);
        assert.ok(rail ? no.y + no.h < paint.y : no.x + no.w < paint.x);
        for (const target of [no, paint]) assert.ok(rail ? target.x >= surface.w : target.y >= surface.h);
      }
    }
  }
});
