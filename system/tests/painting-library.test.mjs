import test from "node:test";
import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { createHash } from "node:crypto";
import { PNG } from "pngjs";
import { publicPaintingQuery } from "../backend/mime-media.mjs";
import { parse } from "../public/aesthetic.computer/lib/parse.mjs";
import { npGroups, npSheets, STAMP_USERS, resolveNPAsset, npPaths, npFrameIndex, npFrameAddress }
  from "../public/aesthetic.computer/lib/np-library.mjs";
import { loadNPSource, sourceProposal, npMark, paintNPMark } from "../public/aesthetic.computer/lib/np-source.mjs";
import { nudgePoint, nudgeProposal } from "../public/aesthetic.computer/lib/np-nudge.mjs";
import { npSelection, prepareNPPicker } from "../public/aesthetic.computer/lib/np-picker.mjs";
import { acBrushes, npBrushes, npBrushAddress, prepareNPBrush } from "../public/aesthetic.computer/lib/np-brushes.mjs";
import { NOPAINT_RECOVERED_CATALOG, seededRandom, makeProposal } from "../public/aesthetic.computer/lib/nopaint-proposals.mjs";
import { createNoPaintPiece, appendNoPaintLayer, createNoPaintProposalLayer }
  from "../public/aesthetic.computer/lib/nopaint-pieces.mjs";
import { encodePaintingState, decodePaintingState } from "../public/aesthetic.computer/lib/painting-state.mjs";
import { paintingFrame } from "../public/aesthetic.computer/lib/painting-playback.mjs";
import * as graph from "../public/aesthetic.computer/lib/graph.mjs";
import * as np from "../public/aesthetic.computer/disks/np.mjs";

const root = new URL("../public/", import.meta.url);
const image = (width = 96, height = 80) => ({ width, height, pixels: new Uint8ClampedArray(width * height * 4) });
const api = {
  net: {
    async preload(path) {
      const png = PNG.sync.read(await readFile(new URL(path.slice(1), root)));
      return { img: { pixels: new Uint8ClampedArray(png.data), width: png.width, height: png.height } };
    },
  },
  page(buffer) { if (buffer) graph.setBuffer(buffer); return api; },
  ink(...rgba) { graph.color(...graph.findColor(...rgba)); return graph; },
  paste: graph.paste, flatten() {},
  wipe() { api.system.nopaint.buffer.pixels.fill(0); return api; },
};
test("every indexed image resolves to its original sheet and a unique one-based address", async () => {
  assert.equal(STAMP_USERS.length, 19);
  assert.equal(npSheets.length, 32);
  const bounds = new Map();
  for (const sheet of npSheets) {
    const bytes = await readFile(new URL(sheet.path.slice(1), root));
    assert.equal(createHash("sha256").update(bytes).digest("hex"), sheet.sha256);
    bounds.set(sheet.path, [bytes.readUInt32BE(16), bytes.readUInt32BE(20)]);
  }
  const totals = { stamp: 0, loop: 0, sprite: 0, texture: 0 };
  const addresses = new Set();
  for (const group of npGroups) {
    const selection = resolveNPAsset(group.address);
    assert.equal(selection.group, group);
    assert.equal(selection.index, null);
    for (const [i, frame] of group.frames.entries()) {
      const { x, y, w, h, sheet } = frame, [width, height] = bounds.get(sheet);
      assert.ok(x >= 0 && y >= 0 && w > 0 && h > 0 && x + w <= width && y + h <= height);
      const address = group.address + ":" + (i + 1);
      const exact = resolveNPAsset(address);
      assert.equal(exact.group.frames[exact.index], frame);
      assert.equal(npFrameAddress(exact, 50000), address);
      assert.deepEqual(npPaths(exact), [sheet]);
      assert.ok(!addresses.has(address));
      addresses.add(address);
      totals[group.kind]++;
    }
  }
  assert.deepEqual(totals, { stamp: 668, loop: 73, sprite: 451, texture: 10 });
  assert.equal(npGroups.filter(g => g.kind === "loop").length, 16);
  assert.equal(resolveNPAsset("np:@ivokyuftaf6666:STAMP:3").address, "np:@Ivokyuftaf6666:stamp:3");
  for (const invalid of ["np:@jeffrey:stamp:0", "np:@jeffrey:stamp:01", "np:@jeffrey:stamp:32",
    "np:@jeffrey:loop:4", "np:@jeffrey:loop:2:5", "np:sprite:walkerella:1:0", "np:__proto__",
    "np:@artist:stamp:1", "np:../sheet.png", "https://example.invalid/x.png"]) {
    assert.equal(resolveNPAsset(invalid), null);
  }
});

test("animation rate, hold duration, pinned frames and prompt modifiers survive the bridge", () => {
  const loop = resolveNPAsset("np:@jeffrey:loop:2");
  assert.deepEqual([0, 14, 15, 30, 45, 60].map(t => npFrameIndex(loop, t)), [0, 0, 1, 2, 3, 0]);
  const held = resolveNPAsset("np:@camille:loop:1");
  assert.deepEqual([35, 36, 71, 72].map(t => npFrameIndex(held, t)), [0, 1, 1, 0]);
  const location = { hostname: "localhost", port: "8080" };
  const args = parse("np:@jeffrey:stamp:7~3~mirror", location);
  assert.equal(args.piece, "np");
  assert.deepEqual(args.colon, ["@jeffrey", "stamp", "7"]);
  assert.deepEqual(args.params, ["3", "mirror"]);
  assert.deepEqual(parse("nopaint~playlist~np:@jeffrey:stamp:7~ac:bits", location).params,
    ["playlist", "np:@jeffrey:stamp:7", "ac:bits"]);
});

test("the media query requires a listed, finished painting with a storage slug", () => {
  const query = publicPaintingQuery("WDv");
  assert.equal(query.code, "WDv");
  assert.deepEqual(query.status, { $in: [null, "done"] });
  assert.deepEqual(query.visibility, { $in: [null, "public"] });
  assert.deepEqual(query.slug, { $type: "string", $ne: "" });
  for (const key of ["nuked", "hidden", "private", "draft", "deleted", "unlisted"]) {
    assert.deepEqual(query[key], { $ne: true }, key);
  }
});

test("only the named public AC painting is loaded and its code retains case", async () => {
  const calls = [];
  const get = { painting: code => ({ by: handle => { calls.push([code, handle]); return { img: image(10, 10) }; } }) };
  const meta = { status: "done", public: true, code: "WDv", handle: "painter" };
  const load = (address, overrides) => loadNPSource(address, { get }, {
    request: async (url, opts) => {
      assert.equal(url, "/api/painting-code?scope=public&code=WDv");
      assert.equal(opts.cache, "no-store");
      return { ok: true, json: async () => ({ ...meta, ...overrides }) };
    },
  });
  for (const flags of [{ status: "wip" }, { public: false }, { public: undefined },
    { nuked: true }, { code: "wdv" }, { handle: "" }]) {
    await assert.rejects(load("ac:painting:WDv", flags), /unavailable/);
  }
  await assert.rejects(load("ac:painting:WDv/../x"), /Unknown/);
  assert.deepEqual(calls, []);
  const source = await load("np:ac:painting:WDv");
  assert.equal(source.group.artist, "@painter");
  assert.deepEqual(calls, [["WDv", "painter"]]);
  const random = seededRandom("test");
  const contract = sourceProposal(source);
  const score = contract.generate({ base: makeProposal(random, 32, 32), random, width: 32, height: 32 });
  assert.equal(contract.mark(score, 4).frame, "np:ac:painting:WDv");
  assert.doesNotMatch(JSON.stringify(score), /pixels|https:|token|api\//);
});

test("an AC recording loops through undo and redo, pins the visible step and shares the download", async () => {
  const a = image(8, 6), b = image(8, 6);
  a.pixels.fill(255);
  b.pixels.fill(168);
  const record = [{ label: "new", painting: a }, { label: "line", painting: b },
    { label: "no" }, { label: "yes" }];
  let calls = 0;
  const get = { painting(code, options) {
    assert.equal(code, "WDv");
    assert.equal(options.record, true);
    calls++;
    return { by: () => record };
  } };
  const cache = new Map();
  const request = async () => ({ ok: true, json: () =>
    ({ code: "WDv", public: true, status: "done", handle: "painter" }) });
  const load = address => loadNPSource(address, { get }, { cache, request });
  const loop = await load("ac:painting:WDv:loop");
  const fixed = await load("np:ac:painting:WDv:loop:3");
  assert.equal(calls, 1);
  assert.equal(loop.assets.get(fixed.address), a);
  assert.equal(loop.assets.get("np:ac:painting:WDv:loop:4"), b);
  const pos = { x: 16, y: 16 };
  for (const t of [0, 10, 20, 30, 40]) {
    assert.equal(npMark(loop, t, pos).frame, loop.address + ":" + (1 + t / 10 % 4));
    assert.equal(npMark(fixed, t, pos).frame, fixed.address);
  }
  const target = image(32, 32);
  api.page(target);
  paintNPMark(api, loop, npMark(loop, 20, pos));
  assert.equal(target.pixels[(16 * 32 + 16) * 4], 255);
  await assert.rejects(load("ac:painting:WDv:loop:0"), /Unknown/);
  await assert.rejects(load("ac:painting:WDv:loop:5"), /No such/);
});

test("a direct stamp at lift reproduces the selected source frame and records a replayable label", async () => {
  const painting = image(), buffer = image();
  const system = { painting, nopaint: { buffer, brush: { x: 40, y: 33 }, finalEndPoint: { x: 40, y: 33 } } };
  const ctx = { ...api, system, hud: { label() {} }, needsPaint() {}, colon: ["@jeffrey", "stamp", "7"], params: ["3", "mirror"] };
  api.system = system;
  await np.boot(ctx);
  np.brush(ctx);
  assert.ok(!painting.pixels.some(Boolean));
  const before = buffer.pixels.slice();
  assert.ok(before.some(Boolean));
  np.brush({ ...ctx, lift: true });
  api.page(painting);
  assert.equal(np.bake(ctx).label, "np:@jeffrey:stamp:7~3~mirror");
  assert.deepEqual(painting.pixels, before);
});

test("only allowed brushes enter the mix and a playlist preserves order", async () => {
  assert.equal(npSelection(["original-seed"]), null);
  assert.throws(() => npSelection(["mix", "np:camera"]), /Unknown/);
  assert.throws(() => npSelection(["playlist", "ac:https://example.invalid"]), /Unknown/);
  assert.throws(() => npSelection(["mix", "np:sprite:walkerella:0"]), /Unknown/);
  assert.deepEqual([...npBrushes.map(npBrushAddress)].sort(),
    Object.values(NOPAINT_RECOVERED_CATALOG).flat().map(name => "np:" + name).sort());
  const options = npSelection(["mix"]);
  assert.equal(options.addresses.length, 37);
  const all = npSelection(["playlist", "np:all", "ac:all"]);
  assert.equal(all.playlist, true);
  assert.deepEqual(all.addresses, options.addresses);
  const queue = await prepareNPPicker(npSelection(["playlist", "np:box", "ac:bits", "np:box", "ac:shape"]), api);
  assert.deepEqual([0, 1, 2, 3, 4].map(n => queue.at(n)[0].name), ["rect", "bits", "rect", "shape", "rect"]);
  assert.equal(queue.contracts.size, 3);
});

test("every listed brush can preview on an isolated buffer, discard, and regenerate from its seed", async () => {
  const cache = new Map();
  const paper = image();
  for (let i = 0; i < paper.pixels.length; i++) paper.pixels[i] = i % 4 === 3 ? 255 : i % 241;
  const saved = paper.pixels.slice();
  for (const brush of [...npBrushes, ...acBrushes]) {
    const address = npBrushAddress(brush);
    const prepared = await prepareNPBrush(address, api, cache);
    const render = () => {
      const state = prepared.start(paper, "library-test");
      const target = image();
      api.page(target);
      api.system = { nopaint: { buffer: target } };
      prepared.preview(api, state, 80);
      return { score: JSON.stringify(state.score), pixels: target.pixels };
    };
    const preview = render();
    assert.deepEqual(preview, render(), address);
    assert.deepEqual(paper.pixels, saved, address);
  }
  assert.equal(cache.size, new Set(npBrushes.flatMap(b => b.assets || [])).size);
});

test("a short drag ending before the next frame has the same nudged mark as a rendered drag", async () => {
  const standalone = await Promise.all([
    "aura", "banner", "bubbles", "build", "caterpillar", "dark-window", "ellipse",
    "frames", "grid-worm", "softy", "triangle", "vignette", "wafer", "walker",
  ].map(name => import("../public/aesthetic.computer/disks/" + name + ".mjs")));
  async function stroke(disk, mode, from = { x: 96, y: 75 }, to = { x: 103, y: 79 }) {
    const painting = image(200, 160), buffer = image(200, 160), screen = image(300, 210);
    const nopaint = { buffer, startDrag: from, is: name => name === "painting" };
    api.system = { painting, nopaint };
    const ctx = { ...api, screen, hud: { label() {} }, needsPaint() {}, colon: ["line"], params: [] };
    await disk.boot(ctx);
    if (mode !== "batched") {
      for (const pen of mode === "rendered" ? [from, to] : [from]) {
        nopaint.brush = pen;
        (disk.brush || disk.paint)(ctx);
      }
    }
    Object.assign(nopaint, { brush: null, startDrag: null, finalStartDrag: from, finalEndPoint: to });
    disk.brush?.({ ...ctx, lift: true });
    api.page(painting);
    disk.bake(ctx);
    return painting.pixels;
  }
  const softy = standalone.find(piece => piece.nopaintProposal.slug === "softy");
  // The press seeds Softy's start at y=157.86. This real ten-pixel drag
  // used to erase the entire preview on a 160-pixel-high canvas.
  const edge = await stroke(softy, "batched", { x: 85, y: 82 }, { x: 100, y: 92 });
  assert.ok(edge.some(Boolean), "the first stamp stays on the bottom edge");
  for (const disk of [np, ...standalone]) {
    const pixels = await stroke(disk, "rendered");
    assert.ok(pixels.some(Boolean), disk.meta().title);
    for (const mode of ["batched", "late lift"]) {
      assert.ok((await stroke(disk, mode)).every((v, i) => v === pixels[i]), disk.meta().title + " " + mode);
    }
  }
});

test("Nudge moves the preview of every brush and returns exactly to its original pixels", async () => {
  const cache = new Map(), paper = image(260, 200);
  for (let i = 0; i < paper.pixels.length; i++) paper.pixels[i] = i % 4 === 3 ? 255 : i % 241;
  const saved = paper.pixels.slice();
  const from = { x: 130, y: 100 }, to = { x: 141, y: 93 };
  for (const brush of [...npBrushes, ...acBrushes]) {
    const address = npBrushAddress(brush);
    const prepared = await prepareNPBrush(address, api, cache);
    const state = prepared.start(paper, "library-test");
    const draw = () => {
      const target = image(paper.width, paper.height);
      api.page(target);
      api.system = { nopaint: { buffer: target } };
      prepared.preview(api, state, 120);
      return target.pixels;
    };
    const before = draw();
    prepared.nudge(state, from, to, paper);
    const moved = draw();
    assert.ok(state.score.nudge, address);
    assert.ok(moved.some((v, i) => v !== before[i]), address);
    prepared.nudge(state, from, { x: 619, y: -27 }, paper);
    prepared.nudge(state, from, to, paper);
    assert.deepEqual(draw(), moved, address);
    prepared.nudge(state, from, from, paper);
    assert.equal(state.score, state.original, address);
    assert.deepEqual(draw(), before, address);
    assert.deepEqual(paper.pixels, saved, address);
  }
});

test("all 37 suggestions move, can rewind, and leave accepted pixels alone", async () => {
  const paper = image(160, 128), cache = new Map(), target = image(160, 128);
  const random = seededRandom("motion paper");
  for (let i = 0; i < paper.pixels.length; i++) paper.pixels[i] = i % 4 === 3 ? 255 : random() * 255;
  const saved = paper.pixels.slice();
  const brushes = [...npBrushes, ...acBrushes];
  assert.equal(brushes.length, 37);
  for (const contract of brushes) {
    const address = npBrushAddress(contract);
    const prepared = await prepareNPBrush(address, api, cache);
    const state = prepared.start(paper, "motion-1");
    function draw(tick) {
      target.pixels.fill(0);
      api.page(target);
      api.system = { painting: paper, nopaint: { buffer: target } };
      prepared.preview(api, state, tick);
      return createHash("sha256").update(target.pixels).digest("hex");
    }
    const ticks = [0, 6, 21, 41, 60, 82, 119, 135, 182, 240, 291];
    const seen = ticks.map(draw);
    assert.ok(new Set(seen).size > 1, address + " stayed still");
    for (const index of [0, 3, 3, 8, 6, 10]) {
      assert.equal(draw(ticks[index]), seen[index], address + " replay at " + ticks[index]);
    }
    assert.deepEqual(paper.pixels, saved, address);
  }
});

test("Spin interpolates between tenths, completes a full turn and bakes the displayed frame", async () => {
  const painting = image(128, 96), buffer = image(128, 96);
  for (let i = 0; i < painting.pixels.length; i++) painting.pixels[i] = i % 4 === 3 ? 255 : i % 251;
  const original = painting.pixels.slice();
  const spin = await prepareNPBrush("np:spin", api);
  const state = spin.start(painting, "spin-1");
  const period = 360 * 6 / state.score.brush.parameters.speed;
  const preview = t => state.effect.sample(state.score, t);
  const start = preview(0);
  assert.notDeepEqual(start, preview(1));
  assert.notDeepEqual(preview(310), preview(407));
  assert.deepEqual(preview(period), start);
  const pen = { x: 85, y: 32 };
  const nopaint = { is: () => true, buffer, brush: pen, startDrag: pen, finalEndPoint: pen };
  const system = api.system = { painting, nopaint };
  const ctx = { ...api, system, colon: ["spin"], params: [], hud: { label() {} }, needsPaint() {} };
  await np.boot(ctx);
  np.brush(ctx);
  assert.equal(nopaint.buffer.replacesPainting, true);
  const first = buffer.pixels.slice();
  for (let i = 0; i < 88; i++) np.sim(ctx);
  np.brush(ctx);
  const shown = buffer.pixels.slice();
  assert.notDeepEqual(first, shown);
  assert.deepEqual(painting.pixels, original);
  // A lift can arrive before the next paint. It must not commit a later angle.
  for (let i = 0; i < 4; i++) np.sim(ctx);
  np.brush({ ...ctx, lift: true });
  np.bake(ctx);
  assert.deepEqual(painting.pixels, shown);
  assert.equal(nopaint.buffer.replacesPainting, false);
});

test("late and near-edge proposals still have a mark to nudge", async () => {
  const paper = image(200, 160), cache = new Map();
  for (const [name, seed, tick] of [
    ["bubbles", 46, 1440], ["build", 36, 55], ["caterpillar", 27, 640],
    ["dark-window", 16, 1440], ["walker", 0, 55], ["triangle", 20, 241],
  ]) {
    const brush = await prepareNPBrush("np:" + name, api, cache);
    const state = brush.start(paper, "nudge-survey-" + seed);
    function draw() {
      const layer = image(paper.width, paper.height);
      api.page(layer);
      api.system = { nopaint: { buffer: layer } };
      brush.preview(api, state, tick);
      assert.ok(layer.pixels.some((v, i) => i % 4 === 3 && v), name);
      return layer.pixels;
    }
    const before = draw();
    const from = { x: 100, y: 80 }, to = { x: seed % 2 ? 113 : 87, y: seed % 3 ? 89 : 71 };
    brush.nudge(state, from, to, paper);
    const after = draw();
    assert.ok(after.some((v, i) => v !== before[i]), name);
    brush.nudge(state, from, from, paper);
    assert.deepEqual(draw(), before, name);
  }
});

test("Breathe moves actual pixels even at the low end of its swing", async () => {
  const paper = image(200, 160);
  for (let i = 0; i < paper.pixels.length; i += 4) {
    paper.pixels[i] = (i / 4) % paper.width;
    paper.pixels[i + 3] = 255;
  }
  const brush = await prepareNPBrush("np:breathe", api);
  const state = brush.start(paper, "nudge-survey-1");
  const before = state.composite;
  assert.ok(before.some((v, i) => v !== paper.pixels[i]));
  brush.nudge(state, { x: 100, y: 80 }, { x: 113, y: 89 }, paper);
  assert.ok(state.composite.some((v, i) => v !== before[i]));
});

test("Mirror nudges the reflection axis without clipping the result to a filter spot", async () => {
  const paper = image(200, 160);
  for (let i = 0; i < paper.pixels.length; i += 4) {
    paper.pixels[i] = (i / 4) % paper.width;
    paper.pixels[i + 3] = 255;
  }
  const mirror = await prepareNPBrush("np:mirror", api);
  const state = mirror.start(paper, "nudge-survey-0");
  const from = { x: 100, y: 80 };
  const { axis, direction } = state.original.brush.parameters;
  const dx = axis > 100 ? -13 : 13;
  mirror.nudge(state, from, { x: 100 + dx, y: 80 }, paper);
  assert.equal(state.score.nudge.mode, "axis");
  assert.equal(state.score.brush.parameters.axis, axis + dx);
  const reflect = axis + dx - direction;
  assert.equal(state.composite[4 * reflect], reflect + 2 * direction);
  assert.equal(paper.pixels[4 * reflect], reflect);
  mirror.nudge(state, from, from, paper);
  assert.equal(state.composite, state.full);
});

test("Nudge uses painting coordinates and cycles endpoints, vertices, and size", async () => {
  const paper = image(200, 160);
  assert.deepEqual(nudgePoint({ x: 70, y: 44 }, { x: 20, y: 24, w: 100, h: 80 }, paper), { x: 100, y: 40 });
  const score = async name => (await prepareNPBrush("np:" + name, api)).start(paper, "nudge").score;
  const move = (initial, turn = 0) => nudgeProposal(initial,
    { x: 199, y: 159 }, { x: 202, y: 161 }, paper, turn);
  const line = await score("line");
  const a = move(line), b = move(a, 1);
  assert.deepEqual(a.points.at(-1), line.points.at(-1));
  assert.deepEqual(b.points[0], a.points[0]);
  assert.equal(b.points.at(-1).x, line.points.at(-1).x + 3);
  assert.equal(b.points[0].y, line.points[0].y + 2);
  const triangle = await score("triangle");
  const changed = move(triangle, 5);
  assert.equal(changed.nudge.index, 2);
  assert.deepEqual(changed.points.slice(0, 2), triangle.points.slice(0, 2));
  assert.equal(changed.points[2].x, triangle.points[2].x + 3);
  for (const name of ["box", "ellipse"]) {
    const original = await score(name);
    const placed = move(original), resized = move(placed, 1);
    const [x, size] = name === "box" ? ["x", "w"] : ["cx", "rx"];
    assert.equal(placed[x], original[x] + 3);
    assert.equal(resized[x], placed[x]);
    assert.equal(resized[size], placed[size] + 3);
  }
});

test("a nudged filter affects only its circle and never accumulates on the painting", async () => {
  const paper = image(60, 40);
  paper.pixels.fill(53);
  const filter = await prepareNPBrush("np:invert", api);
  const state = filter.start(paper, "filter");
  const red = (x, y) => state.composite[4 * (x + y * paper.width)];
  const origin = { x: 30, y: 20 };
  filter.nudge(state, origin, { x: 2, y: 2 }, paper);
  assert.equal(red(0, 0), 202);
  assert.equal(red(3, 11), 53);
  filter.nudge(state, origin, { x: 70, y: 40 }, paper);
  assert.equal(red(0, 0), 53);
  assert.equal(red(59, 39), 202);
  assert.ok(paper.pixels.every(v => v === 53));
});

test("accepted pixels and the exact frame replay after the atlas disappears", async () => {
  const source = await loadNPSource("np:@jeffrey:loop:2", api);
  const mark = npMark(source, 32, { x: 40, y: 31, scale: 2 });
  assert.equal(mark.frame, "np:@jeffrey:loop:2:3");
  const paper = image(), proposal = image();
  let piece = createNoPaintPiece({ seed: "roundtrip", ...paper });
  api.page(proposal);
  paintNPMark(api, source, mark);
  api.page(paper).paste(proposal);
  const layer = createNoPaintProposalLayer({
    piece, proposal: { kind: source.address, mark }, proposalNumber: 1, proposalFrame: 32, pixels: proposal.pixels,
  });
  piece = appendNoPaintLayer(piece, layer, paper.pixels);
  source.assets.clear();
  const decoded = await decodePaintingState(await encodePaintingState(piece));
  assert.deepEqual(decoded.layers[1].code.score.proposal.mark, mark);
  assert.deepEqual(paintingFrame(api, decoded, 1).pixels, paper.pixels);
});
