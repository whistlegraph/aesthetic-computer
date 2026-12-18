import test from "node:test";
import assert from "node:assert/strict";
import { createFrameChart } from "../public/aesthetic.computer/lib/frame-chart.mjs";
import { layoutPieceMeter, renderFrameMeter } from "../public/aesthetic.computer/lib/frame-meter.mjs";

test("a Mac process sample cannot extend the overlay onto the controls", () => {
  const chart = createFrameChart();
  const rows = ["WebGPU", "1 ms GPU", "wk", "pnt", "cpu", "gpu", "mem"];
  const small = { width: 350, height: 177 };
  const fit = layoutPieceMeter(chart, rows, small);
  assert.ok(fit.top + fit.height < small.height / 2);
  assert.deepEqual(fit.rows, rows.slice(0, 4));
  assert.equal(fit.height, layoutPieceMeter(chart, rows.slice(0, 4), small).height);
  assert.equal(fit.left + fit.width + 3, small.width);
  const phone = layoutPieceMeter(chart, rows, { width: 197, height: 361 });
  assert.equal(phone.height, 12);
  assert.ok(phone.width < 50);
  assert.deepEqual(layoutPieceMeter(chart, rows, { width: 800, height: 480 }).rows, rows);
});

test("FPS numbers appear before any piece or font has loaded", () => {
  const chart = createFrameChart();
  chart.sample(0);
  chart.sample(1000 / 60);
  const rows = [{ label: "pnt", value: .3, text: "5.0" }, "WebGPU"];
  const fit = chart.layout(rows, { screenW: 250, screenH: 170 });
  const meter = renderFrameMeter(chart, fit);
  assert.equal(meter.width * meter.height * 4, meter.pixels.length);
  assert.equal(meter.left + meter.width + 6, 250);
  const digit = [];
  for (let row = 2; row < 9; row++) {
    let scan = "";
    for (let x = 3; x < 10; x++) {
      scan += meter.pixels[(meter.width * row + x) * 4 + 3] === 255 ? "#" : ".";
    }
    digit.push(scan);
  }
  assert.deepEqual(digit, ["###.###", "#...#.#", "#...#.#", "###.#.#", "#.#.#.#", "#.#.#.#", "###.###"]);
  assert.ok(meter.pixels[3] > 0 && meter.pixels[3] < 255);
  const idle = renderFrameMeter(chart, { ...fit, idle: true });
  assert.notDeepEqual(idle.pixels, meter.pixels);
  const copy = structuredClone(meter, { transfer: [meter.pixels.buffer] });
  assert.deepEqual(renderFrameMeter(chart, fit), copy);
});

test("a short viewport only draws the FPS line and clips long values", () => {
  const chart = createFrameChart();
  const layout = chart.layout(["WebGL2"], { screenW: 44, screenH: 21, top: 3 });
  assert.equal(layout.graph, false);
  assert.deepEqual(layout.rows, []);
  const first = renderFrameMeter(chart, layout);
  assert.equal(first.height, 12);
  assert.ok(first.pixels.some((v, i) => i % 4 === 3 && v === 255));
  const full = chart.layout(["a long piece name ".repeat(10)], { screenW: 74, screenH: 128 });
  assert.doesNotThrow(() => renderFrameMeter(chart, full));
});
