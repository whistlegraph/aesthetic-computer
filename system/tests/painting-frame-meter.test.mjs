import test from "node:test";
import assert from "node:assert/strict";
import { createFrameChart, fitFramePanel, panelWidth, chartInk } from "../public/aesthetic.computer/lib/frame-chart.mjs";
import { layoutPieceMeter, renderFrameMeter } from "../public/aesthetic.computer/lib/frame-meter.mjs";

test("a Mac process sample cannot extend the overlay onto the controls", () => {
  const chart = createFrameChart();
  const rows = ["WebGPU", "1 ms GPU", "wk", "pnt", "cpu", "gpu", "mem"];
  const small = { width: 350, height: 144 };
  const fit = layoutPieceMeter(chart, rows, small);
  assert.ok(fit.top + fit.height < small.height / 2);
  assert.deepEqual(fit.rows, rows.slice(0, 5));
  assert.equal(fit.height, layoutPieceMeter(chart, rows.slice(0, 5), small).height);
  assert.equal(fit.width, 62);
  assert.equal(fit.left + fit.width + 3, small.width);
  const phone = layoutPieceMeter(chart, rows, { width: 197, height: 361 });
  assert.equal(phone.height, 10);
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
  for (let row = 1; row < 8; row++) {
    let scan = "";
    for (let x = 2; x < 9; x++) {
      // Count the green foreground only. The Rax font has an opaque shadow.
      const i = (meter.width * row + x) * 4;
      scan += meter.pixels[i] === 0x77 && meter.pixels[i + 1] === 0xdd ? "#" : ".";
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
  assert.equal(layout.graph, true); // The sparkline now shares the headline.
  assert.deepEqual(layout.rows, []);
  const first = renderFrameMeter(chart, layout);
  assert.equal(first.height, 10);
  assert.ok(first.pixels.some((v, i) => i % 4 === 3 && v === 255));
  const full = chart.layout(["a long piece name ".repeat(10)], { screenW: 74, screenH: 128 });
  assert.doesNotThrow(() => renderFrameMeter(chart, full));
  const drawn = [];
  const measure = text => text.length * 4 - 1;
  chart.draw({ box() {}, measure, text: (value, x) => drawn.push([value, x]) }, full);
  assert.ok(drawn.some(([line]) => line.startsWith("a long")));
  assert.ok(drawn.every(([line, x]) => x + measure(line) <= full.width));
});

test("Rax and AC use the same FPS, backend, graph, icon, bar and text geometry", () => {
  const chart = createFrameChart();
  for (let i = 0; i <= 150; i++) chart.sample(i * 1000 / 144);
  const row = { label: "wk", text: "13%", value: .13 };
  const ac = layoutPieceMeter(chart, [row], {width: 900, height: 660, backend: "webgpu"});
  const rax = fitFramePanel([{ ink: chartInk.get("page"), rows: [
    { icon: "fast", ...row, ink: 0x77dda2 },
  ]}], panelWidth(800), 300, "webgpu");
  function geometry(fit) {
    const calls = [];
    chart.draw({
      text: (...args) => calls.push(["text", ...args]),
      box: (...args) => calls.push(["box", ...args]),
      measure: text => text.length * 4 - 1,
    }, fit);
    return calls;
  }
  assert.deepEqual(geometry(ac), geometry(rax));
  assert.deepEqual(geometry(ac).filter(c => c[0] === "text").map(c => c[1]),
    ["144", "wgpu", "wk", "13%"]);
  const phone = layoutPieceMeter(chart, [row], {width: 190, height: 400, backend: "webgpu"});
  assert.deepEqual(geometry(phone).filter(c => c[0] === "text").map(c => c[1]), ["144","wgpu"]);
});

test("short panels fold lower groups first without modifying the source readings", () => {
  const group = { ink: 0x77dda2, rows: [{ text: "1" }, { text: "2" }] };
  const groups = [group, group, group];
  const mid = fitFramePanel(groups, 62, 46, "webgpu");
  assert.equal(mid.height, 46);
  assert.deepEqual(mid.shown.map(g => g.folded), [false, true, true]);
  assert.deepEqual(mid.shown.map(g => g.y), [10, 28, 37]);
  const tiny = fitFramePanel(groups, 44, 19, "webgl2");
  assert.equal(tiny.omitted, 2);
  assert.equal(tiny.shown.length, 1);
  assert.equal(group.folded, undefined);
});

test("uni contributes readings in AC and draws its own panel only when standalone", async () => {
  const { Cockpit } = await import("../public/aesthetic.computer/uni/cockpit.mjs");
  for (const drawsMeter of [true, false]) {
    const cockpit = new Cockpit(null, { drawsMeter, save() {}, visit() {} });
    cockpit.backend = "webgpu";
    cockpit.setProfiler(true);
    let panels = 0, graphs = 0;
    const chart = cockpit.frameChart;
    const { draw, spark } = chart;
    chart.draw = (...args) => { panels++; draw.call(chart, ...args); };
    chart.spark = (...args) => { graphs++; spark.call(chart, ...args); };
    cockpit.step(0, 0);
    cockpit.draw(640, 360, 16);
    assert.ok(cockpit.meterRows().some(row => row.includes("face")));
    assert.equal(panels, drawsMeter ? 0 : 1);
    assert.equal(graphs, panels, "the clock does not repeat the full meter");
    cockpit.setProfiler(false);
    cockpit.draw(640, 360, 32);
    assert.deepEqual(cockpit.meterRows(), []);
    assert.equal(graphs, panels + 1, "the clock's small meter returns");
  }
});
