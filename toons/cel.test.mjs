// node --test toons/cel.test.mjs
import assert from "node:assert/strict";
import test from "node:test";
import { createCanvas } from "canvas";
import {
  SIZE, INK, SYMBOL, thin, schedule, perform, symbolProblems, writeSymbol, readSymbol,
} from "../system/public/aesthetic.computer/lib/toon-marks.mjs";
import {
  act, boot, fit, layout, leave, meta, named, onStage, paint, pitch, sim, toStage,
} from "../system/public/aesthetic.computer/disks/cel.mjs";
import { Box } from "../system/public/aesthetic.computer/lib/geo.mjs";
import { Button } from "../system/public/aesthetic.computer/lib/ui.mjs";

const paper = [255, 246, 223];

// A wobbly line across the stage: one point every 8 ms.
const line = (y, from = 0, n = 60) =>
  Array.from({ length: n }, (_, i) => [80 + i * 8, y + 20 * Math.sin(i / 5), 0.5, from + i * 8]);

const sample = () => ({
  name: "wing",
  pivot: [320, 400],
  parts: [
    { marks: line(200), color: INK, width: 7, fill: null },
    { marks: line(380, 5000), color: INK, width: 12, fill: "#ffdc31" },
  ],
});

function inked(symbol, ms) {
  const page = createCanvas(SIZE / 2, SIZE / 2), g = page.getContext("2d");
  g.fillStyle = "rgb(" + paper + ")";
  g.fillRect(0, 0, page.width, page.height);
  g.scale(0.5, 0.5);
  const length = perform(g, symbol, ms);
  const { data } = g.getImageData(0, 0, page.width, page.height);
  let count = 0;
  for (let i = 0; i < data.length; i += 4) if (paper.some((v, c) => data[i + c] !== v)) count++;
  return { count, length };
}

test("thin drops crowded points and keeps both ends", () => {
  const marks = Array.from({ length: 200 }, (_, i) => [100 + i * 0.3, 50, 0.5, i]);
  const thinned = thin(marks);
  assert.ok(thinned.length < marks.length / 3);
  assert.deepEqual(thinned[0], marks[0]);
  assert.deepEqual(thinned.at(-1), marks.at(-1));
  for (let i = 1; i < thinned.length - 1; i++) assert.ok(thinned[i][0] - thinned[i - 1][0] >= 1.2 - 1e-9);
  assert.deepEqual(thin(marks.slice(0, 2)), marks.slice(0, 2));
  assert.deepEqual(thin([]), []);
});

test("a symbol written to a file reads back the same", () => {
  const symbol = sample(), text = writeSymbol(symbol), read = readSymbol(text);
  assert.equal(read.format, SYMBOL);
  assert.equal(read.size, SIZE);
  assert.equal(read.name, "wing");
  assert.deepEqual(read.pivot, [320, 400]);
  assert.equal(read.parts.length, 2);
  assert.equal(read.parts[1].fill, "#ffdc31");
  assert.equal(read.parts[0].fill, null);
  assert.equal(read.parts[0].marks.length, 60);
  for (const [i, [x, y, p, ms]] of read.parts[0].marks.entries()) {
    const [ox, oy, , oms] = symbol.parts[0].marks[i];
    assert.ok(Math.abs(x - ox) <= 0.05 && Math.abs(y - oy) <= 0.05);
    assert.equal(p, 0.5);
    assert.equal(ms, oms);
  }
  assert.equal(writeSymbol(read), text); // Rounding settles after one pass.
  assert.deepEqual(readSymbol(JSON.parse(text)), read);
});

test("a bad symbol is refused with sentences that say what to fix", () => {
  assert.deepEqual(symbolProblems(JSON.parse(writeSymbol(sample()))), []);
  assert.match(symbolProblems([])[0], /JSON object/);
  const bad = {
    format: "ac.toon.symbol", version: 1, name: "Left Wing", pivot: [320],
    parts: [{ marks: [[1, "two"]], color: "blue", width: 99, fill: "#12" }, { marks: [] }],
  };
  const problems = symbolProblems(bad).join(" ");
  for (const word of [/name is a short lowercase word/, /pivot is \[x, y\]/, /parts\[0\]: every mark is \[x, y, pressure, ms\]/,
    /color is a #rrggbb hex/, /fill is a #rrggbb hex or null/, /width is between 0 and 60/, /parts\[1\] has no marks/]) {
    assert.match(problems, word);
  }
  assert.match(symbolProblems({ ...bad, name: "wing", pivot: [1, 2], parts: [] }).join(" "), /at least one stroke/);
  assert.throws(() => readSymbol(JSON.stringify(bad)), /name is a short lowercase word/);
  assert.throws(() => readSymbol(writeSymbol({ name: "wing", parts: [] })), /at least one stroke/);
});

test("the schedule keeps each stroke's length and closes long pauses", () => {
  const { parts } = sample(); // The second stroke began 4.5 seconds after the first ended.
  const [a, b] = schedule(parts);
  assert.deepEqual(a, { from: 0, to: 472 });
  assert.deepEqual(b, { from: 472 + 350, to: 472 + 350 + 472 });
  const [, quick] = schedule([parts[0], { ...parts[1], marks: line(380, 572) }]);
  assert.equal(quick.from, 472 + 100); // A short pause is kept as it was.
  const [, shorter] = schedule(parts, { pause: 50 });
  assert.equal(shorter.from, 522);
  assert.deepEqual(schedule([{ marks: [[5, 5, 0.5, 900]] }]), [{ from: 0, to: 60 }]); // A dot still takes a beat.
});

test("a performance lays down ink over time and ends as the whole drawing", () => {
  const symbol = sample();
  const { length } = inked(symbol, 0);
  assert.equal(length, 472 + 350 + 472 + 400);
  const counts = [0, 236, 600, 1058, 1295, length, Infinity].map(ms => inked(symbol, ms).count);
  assert.equal(counts[0], 0);
  assert.ok(counts[1] > 0 && counts[1] < counts[2], "half a stroke is less than a whole one");
  assert.ok(counts[3] > counts[2], "the second stroke starts after the pause");
  assert.ok(counts[3] < counts[5], "the middle has less ink than the end");
  assert.ok(counts[5] > counts[4], "the fill arrives with the closed outline");
  assert.equal(counts[5], counts[6]);
});

test("the address names the symbol", () => {
  assert.equal(named(), "cel");
  assert.equal(named("wing"), "wing");
  assert.equal(named("Left Wing!"), "left-wing");
  assert.equal(named("---"), "cel");
  assert.equal(named("x".repeat(90)).length, 40);
  for (const word of ["Left Wing!", "ÉTÉ 2", "a/b\\c", "9lives"]) {
    assert.deepEqual(symbolProblems(JSON.parse(writeSymbol({ ...sample(), name: named(word) }))), []);
  }
});

test("the stage is a centred square above the controls on any screen", () => {
  for (const [w, h] of [[130, 280], [195, 422], [390, 844], [844, 390], [1280, 720], [320, 320]]) {
    const { bar, boxes, word } = layout(w, h), stage = fit(w, h, bar), side = SIZE * stage.k;
    assert.ok(stage.x >= 0 && stage.y >= 0 && stage.x + side <= w + 1e-9);
    assert.ok(stage.y + side <= word + 1e-9, "the stage stops above the controls");
    assert.ok(Math.abs(stage.x + side / 2 - w / 2) < 1e-9);
    assert.deepEqual(toStage(stage, stage.x, stage.y), [0, 0]);
    const [cx, cy] = toStage(stage, w / 2, (h - bar) / 2);
    assert.ok(Math.abs(cx - 320) < 1e-9 && Math.abs(cy - 320) < 1e-9);
    assert.ok(onStage([cx, cy]));
    assert.ok(!onStage(toStage(stage, w / 2, h - 2)), "the controls are off the stage");

    assert.equal(boxes.length, 20);
    assert.equal(new Set(boxes.map(b => b[1])).size, w < 324 ? 2 : 1, "a narrow phone wraps to a second row");
    for (const [i, [x, y, bw, bh]] of boxes.entries()) {
      assert.ok(x >= 0 && x + bw <= w && y + bh <= h && bw >= 9 && bh >= 16, `control ${i} fits ${w}×${h}`);
      assert.ok(y > 26 && y >= word + 12, "controls stay clear of the corner label and the word line");
      for (const [ox, oy, ow, oh] of boxes.slice(i + 1)) {
        assert.ok(x + bw <= ox || ox + ow <= x || y + bh <= oy || oy + oh <= y, "controls never overlap");
      }
    }
  }
});

test("up the page whistles higher", () => {
  assert.equal(Math.round(pitch(SIZE)), 392);
  assert.equal(Math.round(pitch(0)), 1568);
  assert.ok(pitch(100) > pitch(500));
  assert.equal(pitch(-50), pitch(0));
  assert.equal(pitch(9999), pitch(SIZE));
});

// The piece itself, driven with AC's own Button and Box and a stand-in for the rest.
function studio(t, { width = 195, height = 422, params = [], kept = {}, ram = {} } = {}) {
  const page = createCanvas(width * 2, height * 2), ctx = page.getContext("2d");
  const log = { paints: 0, downloads: [], voices: [], deleted: [] };
  let now = 1000;
  t.mock.method(performance, "now", () => now);
  const store = {
    ...ram,
    persist(key) { kept[key] = JSON.parse(JSON.stringify(this[key])); },
    retrieve: key => Promise.resolve(kept[key]),
    delete(key) {
      delete this[key];
      delete kept[key];
      log.deleted.push(key);
    },
  };
  const sound = { synth(options) {
    const voice = { options, tones: [], killed: null, update: u => voice.tones.push(u.tone), kill: fade => (voice.killed = fade) };
    log.voices.push(voice);
    return voice;
  } };
  const api = {
    params, store, sound, screen: { width, height }, ui: { Button }, geo: { Box },
    hd() {
      ctx.setTransform(2, 0, 0, 2, 0, 0); // AC hands pieces a context scaled to screen units.
      return { ctx, width, height, scale: 2 };
    },
    wipe() {}, pens: () => [], needsPaint: () => log.paints++,
    download: (file, text) => log.downloads.push({ file, text }),
  };
  const send = (name, x, y, more = {}) => act({ ...api, event: {
    is: q => q === name || q === name + ":1" || q === name + ":any", name, x, y, pointer: 1, device: "touch", pressure: 1, ...more,
  } });
  const { bar, boxes } = layout(width, height), stage = fit(width, height, bar);
  const ids = ["ink", "paper", "milk", "gold", "orange", "red", "pink", "blue", "sky", "mint", "teal",
    "fill", "thin", "medium", "thick", "undo", "clear", "pivot", "play", "save"];
  const tap = id => {
    const [x, y, w, h] = boxes[ids.indexOf(id)];
    send("touch", x + w / 2, y + h / 2);
    send("lift", x + w / 2, y + h / 2);
  };
  const toScreen = (sx, sy) => [stage.x + sx * stage.k, stage.y + sy * stage.k];
  // A hand moves a little at a time: about ten stage units between points.
  const drag = (corners, more) => {
    const points = corners.flatMap(([x, y], i) => {
      if (!i) return [[x, y]];
      const [px, py] = corners[i - 1], n = Math.ceil(Math.hypot(x - px, y - py) / 10);
      return Array.from({ length: n }, (_, j) => [px + (x - px) * (j + 1) / n, py + (y - py) * (j + 1) / n]);
    });
    points.forEach(([sx, sy], i) => {
      now += 16;
      send(i ? "draw" : "touch", ...toScreen(sx, sy), more);
    });
    now += 16;
    send("lift", ...toScreen(...points.at(-1)), more);
  };
  const pixel = (sx, sy) => {
    const [x, y] = toScreen(sx, sy);
    return [...ctx.getImageData(Math.round(x * 2), Math.round(y * 2), 1, 1).data].slice(0, 3);
  };
  const wait = ms => {
    now += ms;
    sim(api);
  };
  boot(api);
  t.after(leave);
  return { api, log, kept, store, send, tap, drag, pixel, wait, toScreen, ctx, paint: () => paint(api) };
}

const loop = [[200, 200], [440, 200], [440, 440], [200, 440], [200, 210]];
const inside = [380, 380]; // In the loop, clear of the pivot cross at the middle.
const faint = ([r, g, b]) => r > 150 && r < 230 && g > 150 && g < 230 && b > 140 && b < 210;

test("a drag draws a wet line that whistles, then dries into the drawing", t => {
  const s = studio(t);
  assert.ok(meta().title && meta().desc);
  assert.equal(s.paint(), false);
  assert.deepEqual(s.pixel(100, 100), paper);
  assert.ok(faint(s.pixel(320, 320)) && faint(s.pixel(310, 320)) && faint(s.pixel(320, 332)), "a faint cross marks the pivot");
  assert.deepEqual(s.pixel(320, 290), paper);

  const [x, y] = s.toScreen(100, 500);
  s.send("touch", x, y);
  s.send("draw", ...s.toScreen(300, 300));
  s.send("draw", ...s.toScreen(500, 100));
  s.paint();
  const [voice] = s.log.voices;
  assert.equal(voice.options.type, "whistle");
  assert.equal(voice.options.duration, "🔁");
  assert.ok(voice.options.volume <= 0.2);
  assert.ok(voice.options.tone < voice.tones[0] && voice.tones[0] < voice.tones[1], "the whistle climbs with the pen");
  assert.equal(voice.killed, null);
  const wet = s.pixel(300, 300);
  assert.ok(wet.every(v => v < 30), "the stroke under the pen is wet and dark");
  s.send("lift", ...s.toScreen(500, 100));
  assert.ok(voice.killed > 0, "the whistle fades when the pen lifts");
  s.wait(600);
  s.paint();
  assert.deepEqual(s.pixel(300, 300), [25, 24, 53], "dry ink");
  assert.equal(s.ctx.getTransform().a, 2, "the context comes back as it was lent");
  assert.deepEqual(s.kept["cel:cel"].parts[0].marks.map(m => m.slice(0, 3)), [[100, 500, 0.5], [300, 300, 0.5], [500, 100, 0.5]]);

  const quiet = s.log.paints;
  s.wait(1000);
  assert.equal(s.log.paints, quiet, "a dry picture asks for no more frames");
});

test("fill closes the stroke into a flat shape; off draws an open coloured line", t => {
  const s = studio(t);
  s.tap("gold");
  s.tap("fill");
  s.tap("thick");
  s.drag(loop);
  s.tap("fill");
  s.tap("blue");
  s.tap("thin");
  s.drag([[100, 560], [540, 560]]);
  s.wait(600);
  s.paint();
  assert.deepEqual(s.pixel(...inside), [255, 220, 49], "gold inside");
  assert.deepEqual(s.pixel(320, 200), [25, 24, 53], "ink outline");
  assert.deepEqual(s.pixel(320, 560), [50, 87, 236], "a blue line");
  const [shape, open] = s.kept["cel:cel"].parts;
  assert.deepEqual([shape.color, shape.fill, shape.width], [INK, "#ffdc31", 12]);
  assert.deepEqual([open.color, open.fill, open.width], ["#3257ec", null, 4]);
  assert.ok(open.marks[0][3] > shape.marks.at(-1)[3], "time runs on from the first touch of the drawing");
  assert.equal(shape.marks[0][3], 0);
});

test("a pen's pressure is recorded; a mouse and a finger read as a half", t => {
  const s = studio(t);
  s.drag([[100, 100], [200, 100]], { device: "pen", pressure: 0.82 });
  s.drag([[100, 200], [200, 200]], { device: "mouse", pressure: 1 });
  s.drag([[100, 300], [200, 300]], { device: "pen", pressure: 0 });
  assert.deepEqual(s.kept["cel:cel"].parts.map(p => p.marks[0][2]), [0.82, 0.5, 0.5]);
});

test("a very long scribble is thinned until it fits in a symbol", t => {
  const s = studio(t);
  const spiral = Array.from({ length: 5000 }, (_, i) => [320 + (20 + i / 20) * Math.cos(i / 9), 320 + (20 + i / 20) * Math.sin(i / 9)]);
  s.send("touch", ...s.toScreen(...spiral[0]));
  for (const point of spiral.slice(1)) s.send("draw", ...s.toScreen(...point));
  s.send("lift", ...s.toScreen(...spiral.at(-1)));
  const { marks } = s.kept["cel:cel"].parts[0];
  assert.ok(marks.length > 1000 && marks.length <= 2000, marks.length + " marks");
  assert.deepEqual(symbolProblems(s.kept["cel:cel"]), []);
});

test("undo, a clear that asks twice, and a pivot set by the next tap", t => {
  const s = studio(t);
  s.drag(loop);
  s.drag([[100, 560], [540, 560]]);
  s.tap("undo");
  assert.equal(s.kept["cel:cel"].parts.length, 1);
  s.tap("pivot");
  s.send("touch", ...s.toScreen(480, 96));
  s.send("lift", ...s.toScreen(480, 96));
  assert.deepEqual(s.kept["cel:cel"].pivot, [480, 96]);
  assert.equal(s.kept["cel:cel"].parts.length, 1, "the pivot tap draws nothing");

  s.tap("clear");
  assert.equal(s.kept["cel:cel"].parts.length, 1, "one tap only asks");
  s.tap("thin");
  s.tap("clear");
  assert.equal(s.kept["cel:cel"].parts.length, 1, "another control calls the clear off");
  s.tap("clear");
  assert.equal(s.kept["cel:cel"], undefined);
  assert.deepEqual(s.log.deleted, ["cel:cel"]);
  s.wait(600);
  s.paint();
  assert.deepEqual(s.pixel(320, 200), paper);
});

test("save validates, downloads the symbol file and the piece reopens it", async t => {
  const kept = {};
  const s = studio(t, { params: ["Left Wing"], kept });
  s.tap("save");
  assert.equal(s.log.downloads.length, 0, "an empty drawing is not a symbol");
  s.tap("red");
  s.tap("fill");
  s.drag(loop);
  s.tap("save");
  const [{ file, text }] = s.log.downloads;
  assert.equal(file, "left-wing.toon-symbol.json");
  const symbol = readSymbol(text);
  assert.equal(symbol.name, "left-wing");
  assert.equal(symbol.parts[0].fill, "#ff4054");
  assert.deepEqual(kept["cel:left-wing"], symbol);
  leave();

  for (const ram of [{ "cel:left-wing": symbol }, {}]) { // Still in memory, then only on disk.
    const again = studio(t, { params: ["left-wing"], kept, ram });
    await Promise.resolve();
    again.wait(600);
    again.paint();
    assert.deepEqual(again.pixel(...inside), [255, 64, 84], "the saved drawing is back");
    again.tap("save");
    assert.equal(again.log.downloads[0].text, text);
    leave();
  }
  const other = studio(t, { params: ["tail"], kept });
  await Promise.resolve();
  other.paint();
  assert.deepEqual(other.pixel(...inside), paper, "another name starts blank");
});

test("play performs the drawing again and returns to it", t => {
  const s = studio(t);
  s.tap("gold");
  s.tap("fill");
  s.drag(loop);
  s.wait(600);
  s.paint();
  const whole = s.ctx.canvas.toBuffer("raw");
  s.tap("play");
  s.paint();
  assert.deepEqual(s.pixel(...inside), paper, "the page starts empty");
  assert.deepEqual(s.pixel(200, 200), paper);
  s.wait(30);
  s.paint();
  assert.ok(s.pixel(200, 200).every(v => v < 30), "the first of the line, wet");
  assert.deepEqual(s.pixel(320, 440), paper, "the far side is not drawn yet");
  const before = s.log.paints;
  s.wait(16);
  assert.equal(s.log.paints, before + 1, "playing asks for every frame");
  s.wait(2000);
  s.paint();
  s.wait(16);
  s.paint();
  assert.deepEqual(s.pixel(...inside), [255, 220, 49], "dry, with its colour up");
  s.wait(1000);
  s.paint();
  assert.deepEqual(s.ctx.canvas.toBuffer("raw"), whole, "the drawing is as it was");
});

test("a stroke that wanders over the controls presses none of them", t => {
  const s = studio(t);
  const { boxes } = layout(195, 422), [x, y, w, h] = boxes[15]; // Undo.
  const from = s.toScreen(320, 600), drag = { x: from[0], y: from[1] }; // AC reports where a drag began.
  s.send("touch", ...from, { drag });
  s.send("draw", from[0], y - 4, { drag });
  s.send("draw", x + w / 2, y + h / 2, { drag });
  s.send("lift", x + w / 2, y + h / 2, { drag });
  assert.equal(s.kept["cel:cel"].parts.length, 1, "the stroke ends over undo and stays");
  assert.deepEqual(s.kept["cel:cel"].parts[0].marks.at(-1).slice(0, 2), [s.kept["cel:cel"].parts[0].marks.at(-1)[0], 640], "marks stop at the edge of the stage");

  const off = { x: 4, y: 300 }; // A thumb that lands on the dark and slides onto undo.
  s.send("touch", 4, 300, { drag: off });
  s.send("draw", x + w / 2, y + h / 2, { drag: off });
  s.send("lift", x + w / 2, y + h / 2, { drag: off });
  assert.equal(s.kept["cel:cel"].parts.length, 1, "only a tap that starts on a control presses it");
});

test("leaving, a cancelled gesture and a resize never strand the whistle or a button", t => {
  const s = studio(t);
  s.send("touch", ...s.toScreen(300, 300));
  leave();
  assert.ok(s.log.voices[0].killed > 0);
  boot(s.api);
  s.send("touch", ...s.toScreen(300, 300));
  s.send("ui:cancel-interactions", 0, 0);
  assert.ok(s.log.voices[1].killed > 0);
  assert.equal(s.kept["cel:cel"].parts.length, 1, "the cancelled stroke is kept");

  s.send("touch", 2, 2, { hudButtonActive: true });
  s.send("touch", 97, 420); // Below the stage, between nothing.
  assert.equal(s.log.voices.length, 2, "the corner label and the bar draw nothing");

  s.api.screen = { width: 600, height: 300 };
  s.send("reframed");
  const { boxes } = layout(600, 300);
  const [x, y, w, h] = boxes[15];
  s.send("touch", x + w / 2, y + h / 2);
  s.send("lift", x + w / 2, y + h / 2);
  assert.equal(s.kept["cel:cel"], undefined, "undo is under the finger at its new place");

  s.api.sound = undefined; // No audio: the pen still draws.
  s.send("touch", 300, 100);
  s.send("lift", 300, 100);
  assert.equal(s.kept["cel:cel"].parts.length, 1);
});

test("without the HD layer the same picture fills the pixel buffer", t => {
  const saved = globalThis.OffscreenCanvas;
  globalThis.OffscreenCanvas = function(w, h) { return createCanvas(w, h); };
  t.after(() => {
    if (saved === undefined) delete globalThis.OffscreenCanvas;
    else globalThis.OffscreenCanvas = saved;
  });
  const s = studio(t, { width: 160, height: 220 });
  s.drag(loop);
  const pixels = new Uint8ClampedArray(160 * 220 * 4);
  assert.equal(paint({ screen: { width: 160, height: 220, pixels } }), false);
  assert.ok(new Set(pixels).size > 48);
  assert.ok(pixels.every((value, i) => i % 4 !== 3 || value === 255));
});
