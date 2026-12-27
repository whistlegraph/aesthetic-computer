import { test } from "node:test";
import assert from "node:assert/strict";
import { createCanvas } from "canvas";
import * as disk from "../system/public/aesthetic.computer/disks/flower-eater.mjs";
import * as cart from "../system/public/aesthetic.computer/lib/flower-eater/cartridge.mjs";
import { game, pixels } from "../system/public/aesthetic.computer/lib/flower-eater/game.mjs";
import {
  address,
  bloomX,
  duration,
  finished,
  reachable,
  record,
} from "../system/public/aesthetic.computer/lib/flower-eater/meadow.mjs";
import { cue, cuts, reelMs } from "../system/public/aesthetic.computer/lib/flower-eater/voice.mjs";
import { flowerEaterBundle } from "../rax/flower-eater-bundle.mjs";

const day = "2026-12-27";
const identical = (a, b) =>
  Buffer.from(a.buffer, a.byteOffset, a.byteLength).equals(
    Buffer.from(b.buffer, b.byteOffset, b.byteLength),
  );

function canvasHost(t) {
  const previous = globalThis.OffscreenCanvas;
  globalThis.OffscreenCanvas = function (w, h) {
    return createCanvas(w, h);
  };
  t.after(() => {
    if (previous) globalThis.OffscreenCanvas = previous;
    else delete globalThis.OffscreenCanvas;
  });
}

function perform(walk, x) {
  walk.press();
  for (let i = 0; i < duration; i++) {
    walk.step();
    const f = reachable(walk.state);
    if (f && bloomX(walk.state, f) <= x) walk.press();
    if (i % 540 === 0) {
      const before = structuredClone(walk.state);
      walk.render(195, 422);
      walk.render(425, 193);
      assert.deepEqual(walk.state, before);
    }
  }
}

test("resize, replay, skip, save and play again leave the original walk intact", () => {
  const saved = [],
    heard = [],
    links = [];
  let print;
  const walk = game({
    day,
    makeCanvas: createCanvas,
    labelPad: 20,
    onEnd: (run) => saved.push(run),
    onSound: (event, index) => heard.push([event.tick, index]),
    onSave: (c) => {
      print = c;
    },
    onLink: (d) => links.push(address(d)),
  });
  assert.equal(walk.painting(), undefined);
  perform(walk, 67);
  assert.equal(saved.length, 1);
  const demo = saved[0];
  assert.ok(heard.length > 28);
  assert.deepEqual(
    demo.taps,
    heard.map(([tick]) => tick),
  );
  walk.render(195, 422);
  walk.press("Eat", 0.625, 0.77);
  assert.equal(print.width, 1024);
  assert.equal(print.height, 1024);
  const art = pixels(print);
  walk.press("Eat", 0.875, 0.77);
  assert.deepEqual(links, [address(demo)]);
  walk.press("Eat", 0.375, 0.77);
  assert.ok(walk.state.replay);
  for (let t = 0; t < duration; t++) walk.step();
  assert.deepEqual(heard.slice(demo.taps.length), heard.slice(0, demo.taps.length));
  assert.ok(identical(art, pixels(walk.painting())));
  walk.press("Replay");
  walk.press();
  assert.ok(finished(walk.state));
  assert.deepEqual(record(walk.state), demo);
  assert.equal(saved.length, 1);
  assert.equal(heard.length, demo.taps.length * 2 + 1);
  walk.press("Again");
  assert.equal(walk.state.day, day);
  assert.deepEqual(walk.state.taps, [0]);
  assert.equal(walk.state.replay, null);
  const different = game({ day, makeCanvas: createCanvas });
  perform(different, 116);
  assert.ok(!identical(art, pixels(different.painting())));
});

test("AC ticks twice per game step and saves only a finished local performance", async (t) => {
  canvasHost(t);
  const writes = [],
    sounds = [],
    sent = [],
    files = [];
  const store = { persist: (key) => writes.push(store[key]), retrieve: async () => null };
  const api = {
    store,
    params: [day],
    clock: { time: () => new Date(day) },
    net: { preload: async (name) => name },
    send: (data) => sent.push(data),
    download: (...args) => files.push(args),
    sound: {
      play(name, options) {
        sounds.push(options);
        return { kill() {} };
      },
    },
    screen: { width: 192, height: 330, pixels: new Uint8ClampedArray(192 * 330 * 4) },
  };
  const act = (name, extra = {}) =>
    disk.act({ ...api, event: { name, is: (s) => s === name, ...extra } });
  const tick = (n) => {
    for (let i = 0; i < n; i++) disk.sim(api);
  };
  t.after(disk.leave);
  disk.boot(api);
  await Promise.resolve();
  tick(8000);
  assert.equal(writes.length, 0);
  act("keyboard:down:space");
  tick(160);
  act("keyboard:down:space"); // a held key
  act("keyboard:up:space");
  tick(70);
  act("gamepad:0:button:0:push");
  tick(200);
  act("touch", { x: 38, y: 208 });
  tick(2 * duration - 431);
  assert.equal(writes.length, 0);
  tick(1);
  const [run] = writes;
  assert.deepEqual(run.taps, [0, 115, 215]);
  assert.equal(sounds.length, 3);
  assert.equal(sounds[1].from, cue(1).from);
  disk.paint(api);
  assert.ok(api.screen.pixels.some((n) => n));
  act("keyboard:down:s");
  assert.equal(files[0][0], "flower-eater-" + day + ".png");
  assert.equal(files[0][1].pixels.length, 1024 ** 2 * 4);
  act("keyboard:down:l");
  assert.equal(sent[0].content, "https://aesthetic.computer/" + address(run));
  disk.boot({ ...api, params: ["last"] });
  await Promise.resolve();
  act("touch", { x: 5, y: 10 });
  tick(2 * duration);
  assert.equal(writes.length, 1);
  act("keyboard:down:s");
  assert.ok(identical(files[1][1].pixels, files[0][1].pixels));
});

test("opening last cannot interrupt a new walk or resurrect a closed piece", async (t) => {
  canvasHost(t);
  t.after(disk.leave);
  let resolve;
  const demo = { format: "ac.flowerdemo", build: 1, day, taps: [0, 115, 215] };
  const store = {
    retrieve: () =>
      new Promise((done) => {
        resolve = done;
      }),
    persist() {},
  };
  const api = { params: ["last"], net: { preload: async () => "" }, store };
  const eat = () => disk.act({ event: { is: (name) => name === "keyboard:down:space" } });
  disk.boot(api);
  eat();
  resolve(demo);
  await Promise.resolve();
  for (let i = 0; i < 2 * duration; i++) disk.sim(api);
  assert.deepEqual(store["flower-eater:last"].taps, [0]);
  delete store["flower-eater:last"];
  disk.boot(api);
  disk.leave();
  resolve(demo);
  await Promise.resolve();
  assert.doesNotThrow(() => disk.paint({}));
});

test("cartridge bundles the reel, plays once per press, and accepts pointer and pad", async (t) => {
  canvasHost(t);
  const bundle = await flowerEaterBundle();
  assert.equal(bundle.manifest.entry, "cartridge.mjs");
  assert.ok(bundle.files["radio.mp3"].base64.length <= 300000);
  assert.ok(reelMs < 30000);
  for (let n = -1; n <= cuts.length + 40; n++) {
    const q = cue(n);
    assert.ok(q.from < q.to && q.from >= 0 && q.to <= 1);
    assert.ok(q.duration <= 2 && q.volume <= 0.7);
  }
  const samples = [],
    pad = { down: [] },
    pen = { down: true, x: 200, y: 520 },
    keys = [];
  let screen;
  const api = {
    pointer: () => pen,
    keys: () => keys,
    pad: () => pad,
    view: () => ({ width: 1080, height: 1080 }),
    sample: (...args) => samples.push(args),
    bitmap: (...args) => {
      screen = args;
    },
  };
  const ticks = (n) => {
    for (let i = 0; i < n; i++) cart.sim(api);
  };
  cart.boot(api);
  ticks(104);
  assert.equal(samples.length, 1);
  pen.down = false;
  ticks(1);
  pad.down = ["RightTrigger"];
  ticks(58);
  assert.equal(samples.length, 2);
  assert.deepEqual(samples[1], ["radio.mp3", cue(1).offset, cue(1).duration, cue(1).volume]);
  pad.down = [];
  ticks(2);
  keys.push("Space");
  ticks(1);
  assert.equal(samples.length, 3);
  cart.paint(api);
  const [rgba, w, h] = screen;
  assert.ok(rgba instanceof Uint8ClampedArray);
  assert.equal(rgba.length, 4 * w * h);
  assert.ok(rgba.some((c) => c > 0));
});
