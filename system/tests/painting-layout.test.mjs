import assert from "node:assert/strict";
import test from "node:test";
import { color, box, setBuffer } from "../public/aesthetic.computer/lib/graph.mjs";
import { noPaintLayout, noPaintToolName, paintDecisionButton, paintDecisionText } from "../public/aesthetic.computer/lib/nopaint-buttons.mjs";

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

test("the white rim stays inside every No Paint button, even on the last screen row", () => {
  const api = {
    typeface: { glyphs: {} }, // The letters are out of scope here.
    ink(value) {
      color(...(Array.isArray(value) ? value : [value, value, value]));
      return this;
    },
    box(...args) { box(...args); return this; },
  };
  for (const [width, height, display] of [[350, 195], [197, 410, coarse], [410, 197, coarse]]) {
    const pixels = new Uint8ClampedArray(width * height * 4);
    setBuffer({ width, height, pixels });
    const layout = noPaintLayout({ width, height }, null, display);
    for (const [bounds, label, flavor] of [[layout.no, "No", "no"], [layout.paint, "Paint", "paint"],
      [layout.no, "Back", "back"], [layout.paint, "Done", "done"],
      [layout.no, "View", "back"], [layout.paint, "New", "done"]]) {
      const { x, y, w, h } = bounds;
      pixels.fill(0);
      paintDecisionButton(api, { box: bounds, down: true }, label, flavor, 1);
      const at = (i, j) => (i + j * width) * 4;
      const white = (i, j) => pixels.subarray(at(i, j), at(i, j) + 4).every(c => c === 255);
      for (let i = x; i < x + w; i++) assert.ok(white(i, y) && white(i, y + h - 1), label);
      for (let j = y; j < y + h; j++) assert.ok(white(x, j) && white(x + w - 1, j), label);
      assert.ok(!white(x + 1, y + 1));
      assert.equal(pixels.filter((v, i) => i % 4 === 3 && v).length, w * h);
    }
  }
});

test("the tool name stays left of No as the save and nudge text changes", () => {
  const layout = noPaintLayout({ width: 350, height: 195 });
  const labels = new Map();
  const $ = {
    text: { width: str => str.length * 6 },
    typeface: { blockHeight: 8 },
    ink() { return this; }, box() { return this; },
    write(str, { x, y }) { labels.set(str, { x, right: x + this.text.width(str), y }); },
  };
  for (const status of ["WIP #abc", "Saving #abc", "Nudge start", "Nudge rotate"]) {
    for (const tool of ["Line", "Dark Window", "Caterpillar", "Loop 2 @jeffrey"]) {
      labels.clear();
      paintDecisionText($, layout, tool, status);
      const brush = labels.get(tool.split(" @")[0]);
      assert.ok(brush.x > 12 && brush.right < layout.no.x);
      assert.ok(brush.y > layout.bar.y && brush.y + 8 <= layout.bar.y + layout.bar.h);
      assert.ok(labels.get(status).x > layout.paint.x + layout.paint.w);
    }
  }
  for (const [width, height] of [[197, 410], [410, 197]]) {
    const phone = noPaintLayout({ width, height }, null, coarse);
    labels.clear();
    paintDecisionText($, phone, "Softy", "Nudge place");
    assert.ok(labels.get("Softy").right < labels.get("Nudge place").x);
    for (const { right, y } of labels.values()) {
      assert.ok(y + 8 < phone.surface.h && right < phone.surface.w);
    }
  }
});

test("tools use their display names, and explicit media keep their attribution", () => {
  assert.equal(noPaintToolName({ slug: "rect", label: "Box" }), "Box");
  assert.equal(noPaintToolName({ slug: "np:@jeffrey:loop:2" }), "Loop 2 @jeffrey");
  assert.equal(noPaintToolName({ slug: "np:@ella:stamp:9" }), "Stamp 9 @ella");
  assert.equal(noPaintToolName({ slug: "np:ac:painting:dzc:loop:97" }), "Loop #dzc 97");
  assert.equal(noPaintToolName({ slug: "np:ac:painting:dzc" }), "Painting #dzc");
});
