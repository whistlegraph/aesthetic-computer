import test from "node:test";
import assert from "node:assert/strict";
import * as graph from "../public/aesthetic.computer/lib/graph.mjs";
import * as num from "../public/aesthetic.computer/lib/num.mjs";
import * as line from "../public/aesthetic.computer/disks/line.mjs";
import { isKidlispSource } from "../public/aesthetic.computer/lib/kidlisp-url.mjs";
import { parse } from "../public/aesthetic.computer/lib/parse.mjs";
import { Recorder } from "../public/aesthetic.computer/lib/gpu-record.mjs";
import { refreshNPPreview } from "../public/aesthetic.computer/lib/np-nudge.mjs";

test("A quick pen reversal in one frame keeps the return point and the lift position", async t => {
  globalThis.window = new EventTarget();
  globalThis.document = Object.assign(new EventTarget(), { body: new EventTarget() });
  t.after(() => { delete globalThis.window; delete globalThis.document; });
  const { Pen } = await import("../public/aesthetic.computer/lib/pen.mjs");
  const pen = new Pen((x, y) => ({ x, y }));
  function send(type, x, y) {
    window.dispatchEvent(Object.assign(new Event(type), {
      pointerType: "mouse", pointerId: 1, isPrimary: true, x, y, button: 0, buttons: 1,
    }));
  }
  send("pointerdown", 10, 10);
  send("pointermove", 23, 10);
  send("pointermove", 23, 10);
  send("pointermove", 10, 10);
  send("pointermove", 10, 14);
  send("pointerup", 10, 16);
  assert.deepEqual(pen.events.map(e => [e.name, e.x, e.y]), [
    ["touch", 10, 10], ["draw", 23, 10], ["draw", 10, 10], ["draw", 10, 14], ["lift", 10, 16],
  ]);
});

function surface(width = 97, height = 77) {
  return { width, height, pixels: new Uint8ClampedArray(width * height * 4) };
}

function rgba(img, x, y) {
  const i = (y * img.width + x) * 4;
  return [...img.pixels.subarray(i, i + 4)];
}

test("Line has exact tap, horizontal and vertical widths from 1 to 50", () => {
  const image = surface();
  graph.setBuffer(image);
  graph.color(240, 90, 120, 255);
  for (let d = 1; d <= 50; d++) {
    for (const [x, y] of [[48, 38], [82, 38], [48, 70]]) {
      image.pixels.fill(0);
      graph.line(48, 38, x, y, d);
      const vertical = y !== 38;
      let n = 0;
      for (let i = 0; i < (vertical ? image.width : image.height); i++) {
        if (rgba(image, vertical ? i : 48, vertical ? 38 : i)[3]) n++;
      }
      assert.equal(n, d, `width ${d} to ${x},${y}`);
    }
  }
});

test("Round caps and diagonal clipping agree with distance to the segment", () => {
  const image = surface(43, 35);
  graph.setBuffer(image);
  graph.color(10, 202, 181, 255);
  for (const d of [2, 3, 4, 9, 10, 24, 49, 50]) {
    for (const [x, y, X, Y] of [[1,2,40,33], [40,33,1,2], [-8,29,51,5], [25,-20,23,40], [30,12,30,12]]) {
      image.pixels.fill(0);
      graph.line(x, y, X, Y, d);
      const offset = d % 2 ? 0 : 0.5;
      const dx = X - x, dy = Y - y;
      for (let v = 0; v < image.height; v++) for (let u = 0; u < image.width; u++) {
        const a = u - x - offset, b = v - y - offset;
        const t = Math.max(0, Math.min(1, (a * dx + b * dy) / (dx * dx + dy * dy || 1)));
        const dist = (a - dx * t) ** 2 + (b - dy * t) ** 2;
        const expected = dist <= (d * d - 1) / 4 + 1e-8;
        const actual = image.pixels[(v * image.width + u) * 4 + 3] > 0;
        if (expected !== actual) assert.fail(`diameter ${d}, ${x},${y} → ${X},${Y} at ${u},${v}`);
      }
    }
  }
});

// Use the real rasterizer. Exercise a whole pointer packet before paint as
// well as independent previews for every sample.
function brush(size, params) {
  const buffer = surface();
  const np = { buffer, color: num.parseColor(params.slice()), gestureRecord: [], is: () => true,
    cancelStroke() {}, zoomLevel: 1 };
  const api = {
    num, params, colon: [String(size)], system: { nopaint: np, painting: surface() },
    dark: true, theme: { dark: { wipeBG: 32 } },
    hud: { label: value => { api.label = value; } },
    net: { rewrite: value => { api.url = value; } },
    abstract: { bresenham: graph.bresenham, roundBrush: graph.roundBrush,
      fade(name) {
        const fade = graph.parseFadeColor([name, 255]);
        return (t, x, y) => graph.getLocalFadeColor(t, x, y, fade);
      } },
    page(img) { graph.setBuffer(img); return { wipe: () => img.pixels.fill(0) }; },
    ink(value) {
      const [r, g = r, b = r, a = 255] = value;
      graph.color(r, g, b, a);
      return { line: graph.line, pppline: graph.pixelPerfectPolyline };
    },
    setBufferAlpha(img, alpha, region = { x: 0, y: 0, width: img.width, height: img.height }) {
      for (let y = region.y; y < region.y + region.height; y++) {
        for (let x = region.x; x < region.x + region.width; x++) {
          const i = (y * img.width + x) * 4 + 3;
          if (img.pixels[i]) img.pixels[i] = Math.round(alpha * 255);
        }
      }
    },
    flatten() {}, needsPaint() {},
  };
  line.boot(api);
  function event(name, details) {
    api.event = { is: key => name === key, ...details };
    line.act(api);
  }
  function point([x, y], first = false) {
    np.brush = { x, y };
    event(first ? "touch:1" : "draw:1");
  }
  function finish([x, y]) {
    np.finalEndPoint = { x, y };
    line.brush({ ...api, lift: true });
    line.bake({ ...api, paste(img) { assert.equal(img, buffer); } });
    return buffer;
  }
  return { api, event, point, finish, buffer };
}

const path = [[2, 3], [30, 3], [30, 4], [31, 4], [31, 23], [9, 42], [9, 1],
  [55, 36], [5, 15], [98, 75], [93, 75], [54, 3], [8, 68], [8, 12], [-1, 1]];

test("Taps, coalesced moves, lifts and repeated self crossings have stable alpha", () => {
  for (const d of [1, 2, 3, 8, 23, 50]) {
    const render = (frequency) => {
      const b = brush(d, ["hotpink", "128"]);
      path.slice(0, -1).forEach((p, i) => {
        b.point(p, i === 0);
        if (i % frequency === 0) line.brush(b.api);
      });
      return b.finish(path.at(-1));
    };
    const one = render(1), many = render(5);
    assert.deepEqual(one.pixels, many.pixels, `batching, width ${d}`);
    for (let i = 3; i < one.pixels.length; i += 4) assert.ok([0, 128].includes(one.pixels[i]));
    const b = brush(d, ["hotpink", "128"]);
    b.point([25, 25], true);
    assert.deepEqual(rgba(b.finish([25,25]), 25, 25), [255,105,180,128]);
  }
});

test("Repainting an erased area preserves straight RGB across paste paths", () => {
  const crop = { x: 0, y: 0, w: 1, h: 1 };
  for (const scale of [1, 1.5, 2, { scale: 1, crop }, { scale: 2, crop }]) {
    const stamp = surface(1, 1), img = surface(4, 4);
    stamp.pixels.set([255, 105, 180, 128]);
    graph.setBuffer(img);
    graph.paste(stamp, 1, 1, scale);
    assert.deepEqual(rgba(img, 1, 1), [255, 105, 180, 128]);
    graph.paste(stamp, 1, 1, scale);
    assert.deepEqual(rgba(img, 1, 1), [255, 105, 180, 192]);
    assert.deepEqual(rgba(img, 0, 0), [0, 0, 0, 0]);
  }
});

test("Thin and wide erasers remove opacity once per gesture and preserve nearby pixels", () => {
  for (const d of [1, 5, 50]) {
    for (const opacity of [0, 128, 255]) {
      const b = brush(d, ["erase", String(opacity)]);
      const img = b.api.system.painting;
      img.pixels.fill(192);
      b.point([-2, 28], true);
      b.point([55, 28]);
      line.brush(b.api);
      b.point([24, 28]);
      b.finish([63, 28]);
      const alpha = Math.round(192 * (255 - opacity) / 255);
      assert.deepEqual(rgba(img, 35, 28), alpha ? [192, 192, 192, alpha] : [0, 0, 0, 0]);
      assert.deepEqual(rgba(img, 35, 61), [192, 192, 192, 192]);
    }
  }
});

test("Stretching a gradient keeps bends, repeated crossings and the final tip independent of event batching", () => {
  for (const d of [1, 2, 7, 24, 50]) {
    const render = frequency => {
      const b = brush(d, ["fade:red-lime-blue", "128"]);
      path.forEach((p, i) => {
        b.point(p, i === 0);
        if ((i + 1) % frequency === 0) line.brush(b.api);
      });
      return b.finish(path.at(-1)).pixels;
    };
    const together = render(Infinity);
    assert.deepEqual(render(1), together, "separate updates at width " + d);
    assert.deepEqual(render(4), together, "four moves per frame at width " + d);
  }
});

test("One-pixel turns match the pixel-perfect polyline, including crossings", () => {
  const b = brush(1, ["purple"]);
  const ref = surface();
  for (let i = 0; i < path.length; i++) {
    b.point(path[i], i === 0);
    line.brush(b.api);
    if (i === 0) continue;
    ref.pixels.fill(0);
    graph.setBuffer(ref);
    graph.color(128,0,128,255);
    graph.pixelPerfectPolyline(path.slice(0, i + 1).map(([x,y]) => ({x,y})));
    assert.deepEqual(b.buffer.pixels, ref.pixels, "point " + i);
  }
});

test("Comma-separated Line colors route to the brush without intercepting KidLisp programs", () => {
  const route = text => parse(text, { hostname: "localhost" }).path;
  for (const text of ["line:9 255,164,0,175", "line~255,128,0", "line:7 10, 26, 77, 0.5"]) {
    assert.equal(route(text), "aesthetic.computer/disks/line", text);
  }
  assert.equal(route("line 0 0 5 5, ink red"), "(...)");
  assert.equal(isKidlispSource("255,0,0"), true);
});

test("Named, indexed, RGB, grayscale, fractional alpha and fade inputs survive a stroke", () => {
  for (const [args, expected] of [
    [["red"], [255,0,0,255]], [["50","0.5"], [50,50,50,128]],
    [["5","6","7","64"], [5,6,7,64]], [["5,6,7,64"], [5,6,7,64]],
    [["blue","0"], [0,0,255,0]], [["c151","128"], [...num.parseColor(["c151"]).slice(0,3),128]],
  ]) {
    const b = brush(4, args);
    b.point([20,20], true);
    assert.deepEqual(rgba(b.finish([32,20]), 20, 20), expected, args.join(" "));
  }
  const fade = brush(1, ["fade:red-blue","0.5"]);
  fade.point([4,4], true);
  fade.point([6,4]);
  const img = fade.finish([44,4]);
  assert.deepEqual(rgba(img,4,4),[255,0,0,128]);
  assert.deepEqual(rgba(img,24,4),[128,0,128,128]);
  assert.deepEqual(rgba(img,44,4),[0,0,255,128]);
});

test("Solid and gradient taps share the same footprint at every diameter", () => {
  for (let size = 1; size <= 50; size++) {
    const stamp = color => {
      const b = brush(size, [color, "128"]);
      b.point([41, 33], true);
      return b.finish([41, 33]).pixels;
    };
    assert.deepEqual(stamp("fade:red-blue"), stamp("red"), "width " + size);
  }
});

test("Shortcuts keep the brush address and do not turn a middle click into ink", () => {
  const b = brush(3, ["35", "72", "200", "128"]);
  b.event("keyboard:down:[");
  assert.equal(b.api.url, "/line:3~35~72~200~102");
  b.event("keyboard:down:]");
  assert.equal(b.api.url, "/line:3~35~72~200~128");
  b.event("scroll",{y:-10});
  assert.equal(b.api.url, "/line:4~35~72~200~128");
  b.event("touch",{button:1});
  assert.equal(b.api.url, "/line:4~red");
  assert.ok(b.buffer.pixels.every(v=>!v));
  const random = brush(1, ["random","0.5"]);
  random.point([14,14],true);
  assert.equal(rgba(random.finish([18,19]),14,14)[3],128);
});

test("GPU uploads only the dirty brush rectangle, then the baked image and empty preview", () => {
  const base = surface(8, 6), brush = surface(8, 6), screen = surface(80, 60);
  const r = new Recorder();
  const frame = () => {
    r.begin(screen.pixels, 80, 60, base, brush);
    assert.ok(r.image(base, 3, 1, 2));
    assert.ok(r.image(brush, 3, 1, 2));
    return r.take();
  };
  const initial = frame().big;
  assert.equal(initial.painting, true);
  assert.equal(initial.pixels.byteLength, 8 * 12 * 4);
  assert.equal(frame().big, null);
  brush.pixels.fill(45);
  brush.dirty = { x: 1, y: 2, width: 3, height: 2 };
  const change = frame().big;
  assert.deepEqual(change.patch, { x: 1, y: 8, width: 3, height: 2 });
  assert.equal(change.pixels.length, 24);
  assert.ok(change.pixels.every(v => v === 45));
  assert.equal(frame().big, null);
  base.pixels.set(brush.pixels);
  brush.pixels.fill(0);
  brush.dirty = "all";
  const baked = frame().big;
  assert.equal(baked.pixels[3], 45);
  assert.equal(baked.pixels[base.pixels.length+3], 0);
  brush.dirty = { x: 2, y: 1, width: 2, height: 3, both: true };
  const small = frame().big;
  assert.deepEqual(small.patch, { x: 2, y: 1, width: 2, height: 3, secondY: 7 });
  assert.equal(small.pixels.length, 2 * 3 * 4 * 2);
  assert.ok(small.pixels.slice(0, 24).every(v => v === 45));
  assert.ok(small.pixels.slice(24).every(v => v === 0));
  assert.equal(frame().big, null);
});

test("Nudging transfers the changed rows, clears the old position and respects Paint", () => {
  const base = surface(80, 60), brush = surface(80, 60), screen = surface(80, 60);
  const recorder = new Recorder();
  const frame = dirty => {
    brush.dirty = dirty;
    refreshNPPreview(brush);
    recorder.begin(screen.pixels, 80, 60, base, brush);
    recorder.image(base, 0, 0, 1);
    recorder.image(brush, 0, 0, 1);
    return recorder.take().big;
  };
  const dot = (x, y, value) => brush.pixels.set([4, 8, 9, value], 4 * (x + y * 80));
  assert.equal(frame().pixels.length, 80 * 120 * 4);
  assert.equal(frame(), null);
  dot(37, 8, 146);
  const start = frame();
  assert.deepEqual(start.patch, { x: 37, y: 68, width: 1, height: 1 });
  assert.deepEqual(Array.from(start.pixels), [4, 8, 9, 146]);
  brush.pixels.fill(0);
  dot(35, 11, 173);
  const moved = frame();
  assert.deepEqual(moved.patch, { x: 35, y: 68, width: 3, height: 4 });
  assert.deepEqual(Array.from(moved.pixels.slice(8, 12)), [0, 0, 0, 0]);
  assert.deepEqual(Array.from(moved.pixels.slice(-12, -8)), [4, 8, 9, 173]);
  assert.equal(frame(), null);
  base.pixels.set(brush.pixels);
  brush.pixels.fill(0);
  assert.equal(frame("all").pixels.length, 80 * 120 * 4);
  dot(35, 11, 173);
  assert.ok(frame(), "the first mark after Paint can match the previous preview");
  assert.equal(frame(), null);
});

test("Gradient stamps reuse the GPU layer while their palette and label change", () => {
  const base = surface(10, 8), brush = surface(10, 8), screen = surface(80, 60);
  const r = new Recorder(), label = surface(21, 7);
  const frame = () => {
    r.begin(screen.pixels, 80, 60, base, brush);
    r.image(base, 0, 0, 1);
    r.image(brush, 0, 0, 1);
    r.label(label, 0, 0);
    return r.take();
  };
  frame();
  const indexed = { ids: new Uint32Array(80), palette: new Uint32Array(300) };
  const bounds = { x: 1, y: 1, width: 8, height: 6 };
  indexed.ids[11] = 299;
  indexed.palette[299] = 0x808000ff;
  brush.dirty = { ...bounds, indexed };
  const start = frame();
  assert.equal(start.big.indexed, true);
  assert.equal(new Uint32Array(start.big.pixels.buffer)[11], 299);
  assert.equal(new Uint32Array(start.atlas.pixels.buffer).at(-300), 0x808000ff);
  indexed.palette[299] = 0x80ff8000;
  indexed.ids[22] = 25;
  indexed.dirty = { x: 2, y: 2, width: 1, height: 1 };
  brush.dirty = { ...bounds, indexed };
  label.pixels[0] = 111;
  const change = frame();
  assert.equal(change.big.pixels.length, 4);
  assert.deepEqual(change.big.patch, { x: 2, y: 10, width: 1, height: 1 });
  assert.equal(new Uint32Array(change.big.pixels.buffer)[0], 25);
  assert.equal(new Uint32Array(change.atlas.pixels.buffer).at(-300), 0x80ff8000);
  assert.equal(change.atlas.pixels[0], 111);
  brush.dirty = { ...bounds, both: true };
  const lift = frame();
  assert.ok(!lift.big.indexed);
  assert.equal(lift.atlas.height, 7);
  assert.equal(frame().atlas, null);
});

test("A changing label uses one small texture and a static label uploads once", () => {
  const base = surface(8, 6), brush = surface(8, 6), screen = surface(80, 60);
  const label = surface(25, 10);
  const r = new Recorder();
  const frame = () => {
    r.begin(screen.pixels, 80, 60, base, brush);
    r.label(label, 1, 1);
    return r.take();
  };
  const first = frame().atlas;
  assert.equal(first.pixels.length, 1000);
  assert.equal(frame().atlas, null);
  label.pixels.fill(123);
  assert.ok(frame().atlas.pixels.every(p => p === 123));
  assert.equal(frame().atlas, null);
});
