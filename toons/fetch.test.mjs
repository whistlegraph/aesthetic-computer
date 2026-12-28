import assert from "node:assert/strict";
import test from "node:test";
import { createCanvas } from "canvas";
import {
  act, boot, callPup, chaseLoop, cues, draw, fps, frames,
  icon, leave, newShow, paint, preview, sim,
} from "../system/public/aesthetic.computer/disks/toons.mjs";
import { rate, soundtrack } from "./sound.mjs";

test("the same canvas survives the whole take, including the closing iris", () => {
  const page = createCanvas(160, 160), ctx = page.getContext("2d");
  let last, holds = 0;
  for (let f = 0; f < frames; f++) {
    draw(ctx, f);
    const current = page.toBuffer("raw");
    holds = last?.equals(current) ? holds + 1 : 0;
    assert.ok(holds < 3, "picture stuck at frame " + f);
    last = current;
  }
  assert.deepEqual([...ctx.getImageData(80, 80, 1, 1).data], [25, 24, 53, 255]);
});

test("the GIF returns to the exact first drawing after one second", () => {
  const page = createCanvas(160, 160), ctx = page.getContext("2d");
  const take = f => {
    chaseLoop(ctx, f);
    return page.toBuffer("raw");
  };
  const start = take(0);
  assert.notDeepEqual(take(fps / 2), start);
  assert.notDeepEqual(take(fps - 2), start);
  assert.deepEqual(take(fps), start);
});

test("calling the other pups changes the reveal, and replay clears them", () => {
  const show = newShow();
  const page = createCanvas(135, 240), ctx = page.getContext("2d");
  const take = f => {
    draw(ctx, f, show.guests, false, show.tap);
    return page.toBuffer("raw");
  };
  const chase = take(137), alone = take(369);
  for (let i = 0; i < 4; ++i) callPup(show, 0.5, 0.2);
  assert.equal(show.guests, 3);
  assert.deepEqual(take(137), chase);
  assert.notDeepEqual(take(369), alone);
  draw(ctx, 369);
  assert.deepEqual(page.toBuffer("raw"), alone);
});

test("AC wakes for a new frame, skips stale sounds and stops voices on exit", t => {
  let now = 0, paints = 0, sounds = 0, stopped = 0;
  t.mock.method(performance, "now", () => now);
  const sound = new Proxy({}, { get: () => () => {
    sounds++;
    return { kill: fade => { assert.ok(fade > 0); stopped++; } };
  } });
  const ctx = createCanvas(240, 135).getContext("2d");
  ctx.scale(2, 2); // AC hands pieces a pre-scaled HD context.
  const api = { event: { is: name => name === "touch", x: 15, y: 60 },
    screen: { width: 120, height: 67 }, hd: () => ({ ctx }), wipe() {}, sound,
    needsPaint: () => paints++, cursor() {} };
  boot(api);
  assert.equal(paint(api), false);
  const cover = ctx.canvas.toBuffer("raw");
  act(api);
  sim(api);
  assert.equal(sounds, 1);
  const initial = paints;
  now = 20;
  sim(api);
  assert.equal(paints, initial);
  now = 2500;
  sim(api);
  assert.equal(paints, initial + 1);
  assert.equal(sounds, 1 + cues.filter(({ f }) => f >= 58 && f <= 60).length);
  act(api);
  paint(api);
  assert.equal(ctx.getTransform().a, 2);
  assert.notDeepEqual(ctx.canvas.toBuffer("raw"), cover);
  leave();
  assert.ok(stopped > 0);
  boot(api);
  paint(api);
  assert.deepEqual(ctx.canvas.toBuffer("raw"), cover);
  leave();
});

test("the icon and link preview render in the pixel buffer", t => {
  const saved = globalThis.OffscreenCanvas;
  globalThis.OffscreenCanvas = function(w, h) { return createCanvas(w, h); };
  t.after(() => {
    leave();
    if (saved === undefined) delete globalThis.OffscreenCanvas;
    else globalThis.OffscreenCanvas = saved;
  });
  for (const [render, width, height] of [
    [icon, 128, 128], [preview, 150, 78], [preview, 96, 96], [paint, 160, 220],
  ]) {
    const pixels = new Uint8ClampedArray(width * height * 4);
    render({ screen: { width, height, pixels } });
    assert.ok(new Set(pixels).size > 48);
    assert.ok(pixels.every((value, i) => i % 4 !== 3 || value === 255));
  }
});

test("the stereo tape spans every frame and stays below clipping", () => {
  assert.equal(frames / fps, 17);
  for (const [i, { f }] of cues.entries()) {
    assert.ok(Number.isInteger(f) && f >= 0 && f < frames);
    if (i) assert.ok(cues[i - 1].f <= f);
  }
  const saved = globalThis.sampleRate;
  const channels = soundtrack();
  assert.equal(globalThis.sampleRate, saved);
  assert.equal(channels.length, 2);
  assert.notDeepEqual(channels[0], channels[1]);
  for (const channel of channels) {
    assert.equal(channel.length, 17 * rate);
    let peak = 0;
    for (const value of channel) peak = Math.max(peak, Math.abs(value));
    assert.ok(peak > 0.5 && peak < 0.9);
    for (let i = 0; i < channel.length; i += rate) {
      assert.ok(channel.subarray(i, i + rate).some(x => Math.abs(x) > 0.05));
    }
  }
});
