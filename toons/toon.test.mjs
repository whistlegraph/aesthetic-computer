// node --test toons/toon.test.mjs
import assert from "node:assert/strict";
import test from "node:test";
import { createCanvas } from "canvas";
import { stage, toonProblems, captions, eases } from "../system/public/aesthetic.computer/lib/toon.mjs";
import { say, syllables } from "../system/public/aesthetic.computer/lib/toon-voice.mjs";
import woofbark, { script } from "./episodes/woofbark.mjs";
import built from "../system/public/aesthetic.computer/lib/toons/woofbark.mjs";
import { soundtrack, rate } from "./sound.mjs";
import { dub, pack, unpack } from "./voices.mjs";
import * as piece from "../system/public/aesthetic.computer/disks/toon.mjs";

const tiny = () => ({
  format: "ac.toon", version: 1,
  symbols: { dot: { parts: [{ oval: [0, 0, 60, 60], fill: "#ff0000", line: null }] } },
  shots: [{ len: 10, back: [{ kind: "fill", color: "#ffffff" }], cast: [{ id: "dot", use: "dot", keys: [{ f: 0, x: 320, y: 320 }] }] }],
});
const pixel = (g, x, y) => [...g.getImageData(x, y, 1, 1).data];

test("a toon file says what is wrong with it", () => {
  assert.deepEqual(toonProblems(tiny()), []);
  assert.deepEqual(toonProblems(woofbark), []);
  const broken = tiny();
  broken.shots[0].cast[0].use = "nobody";
  assert.match(toonProblems(broken).join(" "), /"nobody", which is not a symbol/);
  assert.throws(() => stage(broken), /not a symbol/);
});

test("the stage is a square in the middle of any screen and backdrops reach the edges", () => {
  for (const [w, h] of [[200, 200], [180, 320], [320, 180]]) {
    const page = createCanvas(w, h), g = page.getContext("2d");
    stage(tiny()).draw(g, 0);
    assert.deepEqual(pixel(g, w / 2, h / 2), [255, 0, 0, 255], `${w}x${h} centre`);
    assert.deepEqual(pixel(g, 1, 1), [255, 255, 255, 255], `${w}x${h} corner`);
  }
});

test("the camera moves the world and leaves the lens layers alone", () => {
  const toon = tiny();
  toon.shots[0].camera = [{ f: 0, x: 320, y: 320, zoom: 1 }, { f: 5, x: 420, y: 320, zoom: 2, ease: "hold" }];
  toon.shots[0].back.push({ kind: "ground", y: 400, color: "#00ff00", width: 0 });
  const page = createCanvas(320, 320), g = page.getContext("2d"), show = stage(toon);
  show.draw(g, 0);
  assert.deepEqual(pixel(g, 160, 160), [255, 0, 0, 255]);
  assert.deepEqual(pixel(g, 160, 230), [0, 255, 0, 255], "ground below its horizon");
  show.draw(g, 6); // The dot is now 100 units left of centre at twice the size: 100 px left on this page.
  assert.deepEqual(pixel(g, 60, 160), [255, 0, 0, 255]);
  assert.deepEqual(pixel(g, 250, 160), [255, 255, 255, 255], "the fill still covers the frame");
  assert.deepEqual(pixel(g, 160, 300), [0, 255, 0, 255], "the ground followed the camera");
});

test("a far actor moves less than a near one", () => {
  const toon = tiny();
  toon.shots[0].cast.push({ use: "dot", depth: 0.5, keys: [{ f: 0, x: 320, y: 120, scale: 0.3 }] });
  toon.shots[0].camera = [{ f: 0, x: 520, y: 320, zoom: 1 }];
  const page = createCanvas(320, 320), g = page.getContext("2d");
  stage(toon).draw(g, 0);
  assert.deepEqual(pixel(g, 60, 160), [255, 0, 0, 255], "the near dot went 100 px left");
  assert.deepEqual(pixel(g, 110, 60), [255, 0, 0, 255], "the far one only 50");
});

test("every backdrop kind draws under a moving camera", () => {
  const page = createCanvas(120, 200), g = page.getContext("2d");
  const kinds = stage(tiny()).backdrops;
  assert.ok(kinds.length >= 20);
  for (const kind of kinds) {
    const toon = tiny();
    toon.shots[0].back = [{ kind: "fill", color: "#ffffff" }, { kind, use: "dot", color: "#0000ff", other: "#00ffff", flash: "#ffff00" }];
    toon.shots[0].camera = [{ f: 0, x: 100, y: 500, zoom: 0.6, turn: 0.4 }, { f: 9, x: 700, y: 100, zoom: 2.2, turn: -0.5 }];
    const show = stage(toon);
    for (let f = 0; f < 10; f += 3) show.draw(g, f);
    assert.deepEqual(pixel(g, 0, 0).length, 4, kind);
  }
});

test("Woof Bark plays through on one canvas without sticking", () => {
  const page = createCanvas(128, 128), g = page.getContext("2d"), show = stage(woofbark);
  let last, holds = 0;
  for (let f = 0; f < show.frames; f++) {
    show.draw(g, f, { taps: [{ x: 0.5, y: 0.5, frame: 100 }] });
    const now = page.toBuffer("raw");
    holds = last?.equals(now) ? holds + 1 : 0;
    assert.ok(holds < 14, "picture stuck at frame " + f);
    last = now;
  }
  assert.deepEqual(pixel(g, 2, 2), [25, 24, 53, 255], "ends on ink");
});

test("each line has a speaker on screen and a pose for every frame", () => {
  const show = stage(woofbark);
  assert.equal(show.lines.length, script.length);
  for (const line of show.lines) {
    const shot = show.shots.find(s => line.f >= s.from && line.f < s.to);
    assert.ok(shot.cast.some(a => a.id === line.who), line.text + " has no " + line.who);
    assert.ok(line.f + line.len <= shot.to, line.text + " runs past its shot");
    if (line.poses) assert.equal(line.poses.length, line.len * 2, line.text);
  }
  assert.match(captions(woofbark), /^WEBVTT\n\n00:00:0\d\.\d{3} --> /);
  assert.equal(captions(woofbark).split(" --> ").length - 1, script.length);
});

test("the built module is the episode without its recordings", () => {
  assert.equal(built.takes, undefined);
  assert.deepEqual(built.shots, JSON.parse(JSON.stringify(woofbark.shots)));
  assert.deepEqual(built.lines, JSON.parse(JSON.stringify(woofbark.lines)));
});

test("a line becomes one note a syllable, and a question climbs", () => {
  assert.deepEqual(syllables("Can it fly?").map(s => s.text), ["can", "it", "fly"]);
  const asked = say("Can it fly?", { voice: { pitch: 400 } }), told = say("It can fly.", { voice: { pitch: 400 } });
  assert.equal(asked.cues.length, 3);
  assert.equal(asked.poses.length, asked.len * 2);
  assert.ok(asked.cues.at(-1).params.tone > asked.cues[0].params.tone);
  assert.ok(told.cues.at(-1).params.tone < told.cues[0].params.tone);
  for (const cue of asked.cues) assert.ok(cue.f >= 0 && cue.f < asked.len);
});

test("recordings survive packing and land where their line starts", () => {
  const tone = Float32Array.from({ length: 2400 }, (_, i) => 0.5 * Math.sin(i / 6));
  const back = unpack(pack(tone));
  assert.equal(back.length, tone.length);
  assert.ok(Math.abs(back[100] - tone[100]) < 1e-3);
  const toon = { stage: { fps: 24 }, lines: [{ f: 24, len: 3, take: "a" }], takes: { a: { rate: 24000, pcm: pack(tone) } } };
  const [left] = dub([new Float32Array(rate * 2), new Float32Array(rate * 2)], toon, rate);
  assert.ok(left.subarray(0, rate - 10).every(v => v === 0), "silent before the line");
  assert.ok(Math.max(...left.subarray(rate, rate + 4800)) > 0.2, "heard at one second");
});

test("the soundtrack is as long as the picture and is not clipped", () => {
  const show = stage(woofbark);
  const [left, right] = dub(soundtrack(show.cues, show.frames, show.fps), woofbark, rate);
  assert.equal(left.length, Math.round(show.frames * rate / show.fps));
  let peak = 0;
  for (let i = 0; i < left.length; i++) peak = Math.max(peak, Math.abs(left[i]), Math.abs(right[i]));
  assert.ok(peak > 0.3 && peak <= 1, "peak " + peak);
});

test("the piece waits for a tap, plays, fires each sound once and cleans up", async () => {
  const page = createCanvas(160, 284), layer = { ctx: page.getContext("2d") };
  const fired = [], played = [], registered = [];
  const voice = () => ({ kill() {} });
  const sound = new Proxy({
    registerSample: (id, data) => registered.push([id, Array.isArray(data)]),
    play: (id, opts) => (played.push(id), voice()),
  }, { get: (t, k) => t[k] || ((params) => (fired.push(k), voice())) });
  const event = name => ({ is: n => n === name, x: 80, y: 142 });
  const api = { hd: () => layer, screen: { width: 160, height: 284 }, wipe() {}, sound, needsPaint() {}, cursor() {}, params: [] };
  let clock = 1000;
  const real = performance.now;
  performance.now = () => clock;
  try {
    piece.boot(api);
    await new Promise(done => setTimeout(done, 20)); // The recordings arrive.
    assert.equal(piece.paint(api), false);
    const poster = page.toBuffer("raw");
    piece.sim(api);
    assert.equal(fired.length, 0, "silent until tapped");
    assert.ok(registered.length === Object.keys(woofbark.takes).length && registered.every(([, plain]) => plain), "recordings handed over as plain arrays");
    piece.act({ ...api, event: event("touch") });
    const show = stage(built);
    for (let f = 0; f <= show.frames + 2; f++) {
      clock = 1000 + f * 1000 / 24 + 1;
      piece.sim(api);
      if (f === 300) { piece.act({ ...api, event: event("touch") }); piece.paint(api); }
    }
    assert.equal(fired.filter(k => k !== "chirp").length, show.cues.filter(c => c.kind !== "chirp").length);
    assert.equal(played.length, show.lines.filter(l => l.take).length, "every recorded line spoken once");
    piece.paint(api);
    assert.ok(page.toBuffer("raw").equals(poster), "back on the poster when it ends");
    piece.leave();
  } finally {
    performance.now = real;
  }
});

test("eases start at nothing and end at everything", () => {
  for (const [name, ease] of Object.entries(eases)) if (name !== "hold") {
    assert.ok(Math.abs(ease(0)) < 1e-9 && Math.abs(ease(1) - 1) < 1e-9, name);
  }
});

// The lens and the lamps need somewhere to work, so these hand the stage a canvas maker.
const lit = { canvas: createCanvas };
const shoot = (toon, frame = 0, opts = lit, size = 320) => {
  const page = createCanvas(size, size), g = page.getContext("2d");
  stage(toon, opts).draw(g, frame);
  return g;
};
const row = (g, y) => { const { width } = g.canvas, d = g.getImageData(0, y, width, 1).data; return Array.from({ length: width }, (_, x) => [d[x * 4], d[x * 4 + 1], d[x * 4 + 2]]); };
const between = (g, y) => row(g, y).filter(([r, gr]) => r > 250 && gr > 20 && gr < 235).length; // Neither the red dot nor the white wall.

test("what is off the focus goes soft, and only with somewhere to blur it", () => {
  const far = tiny();
  far.shots[0].camera = [{ f: 0, focus: 0, blur: 30 }];
  const sharp = between(shoot(tiny()), 160), soft = between(shoot(far), 160);
  assert.ok(soft > sharp + 8, `soft edge ${soft} against ${sharp}`);
  assert.equal(between(shoot(far, 0, {}), 160), sharp, "no canvas maker, no blur, same drawing");
  const near = tiny();
  near.shots[0].camera = [{ f: 0, focus: 1, blur: 30 }];
  assert.equal(between(shoot(near), 160), sharp, "what the lens is focused on stays crisp");
});

test("the dark is dark and a light makes a pool in it", () => {
  const dark = tiny();
  dark.shots[0].ambient = "#000000";
  const g = shoot(dark);
  assert.ok(pixel(g, 4, 4).slice(0, 3).every(v => v < 12), "no light, no wall");
  const lamp = tiny();
  lamp.shots[0].ambient = "#000000";
  lamp.shots[0].lights = [{ at: [320, 320], radius: 200, color: "#ffffff" }];
  const h = shoot(lamp);
  assert.ok(pixel(h, 160, 160)[0] > 200, "the dot is lit");
  assert.ok(pixel(h, 4, 4)[0] < 40, "the corner is not");
  const keyed = tiny();
  keyed.shots[0].ambient = [{ f: 0, color: "#ffffff" }, { f: 9, color: "#000000" }];
  assert.ok(pixel(shoot(keyed, 0), 4, 4)[0] > 240 && pixel(shoot(keyed, 9), 4, 4)[0] < 12, "the light can change through a shot");
});

test("an actor can cast a shadow and hop between its marks", () => {
  const plain = shoot(tiny()).canvas.toBuffer("raw");
  const shady = tiny();
  shady.shots[0].cast[0].shadow = { y: 60, size: 50 };
  assert.ok(!shoot(shady).canvas.toBuffer("raw").equals(plain), "a shadow is drawn");
  const height = toon => {
    const g = shoot(toon, 5), d = g.getImageData(0, 0, 320, 320).data;
    let sum = 0, n = 0;
    for (let y = 0; y < 320; y++) for (let x = 0; x < 320; x++) { const i = (y * 320 + x) * 4; if (d[i] > 200 && d[i + 1] < 60) { sum += y; n++; } }
    return sum / n;
  };
  const walk = tiny(), hop = tiny();
  walk.shots[0].cast[0].keys = [{ f: 0, x: 100, y: 320 }, { f: 10, x: 500 }];
  hop.shots[0].cast[0].keys = [{ f: 0, x: 100, y: 320 }, { f: 10, x: 500, hop: 120 }];
  assert.ok(height(hop) < height(walk) - 30, "it leaves the ground in the middle of a hop");
});

test("Woof Bark plays through the lens: night is darker than day and comes back", () => {
  const show = stage(woofbark, lit), page = createCanvas(96, 96), g = page.getContext("2d");
  const light = frame => { show.draw(g, frame); const d = g.getImageData(0, 0, 96, 96).data; let sum = 0; for (let i = 0; i < d.length; i += 4) sum += d[i] + d[i + 1] + d[i + 2]; return sum / (d.length / 4 * 3); };
  for (let f = 0; f < show.frames; f += 9) show.draw(g, f);
  const at = name => show.shots.find(s => s.name === name);
  const day = light(at("meet").from + 40), night = light(at("problem").from + 2), after = light(at("ants").to - 4);
  assert.ok(night < day - 40, `night ${night | 0} against day ${day | 0}`);
  assert.ok(after > night + 40, `light returns: ${after | 0}`);
});
