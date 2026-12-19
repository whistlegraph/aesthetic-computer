import test from "node:test";
import { setTimeout as sleep } from "node:timers/promises";
import assert from "node:assert/strict";
import { createCanvas, Image } from "canvas";
import { hasCameraPicture, tidePicture, tideSound } from "./live-tide.mjs";

test("a late transition cuts to the new frames without freezing picture or audio", t => {
  const ripple = tidePicture(30);
  t.after(() => ripple.close());
  const jpeg = createCanvas(72, 128).toBuffer("image/jpeg");
  const frames = Array.from({ length: 40 }, () => Buffer.from(jpeg));
  const packets = [];
  // Feed the entire cut before worker callbacks can run.
  for (const [i, picture] of frames.entries()) {
    const packet = ripple.push(picture, i, i >= 10);
    if (packet) packets.push(packet);
  }
  for (let packet; (packet = ripple.flush());) packets.push(packet);
  assert.equal(packets.length, frames.length);
  for (const [i, { picture, pcm }] of packets.entries()) {
    assert.equal(picture, frames[i]);
    assert.equal(pcm, i);
  }
});

test("the camera rejects black, solid, corrupt and incorrectly sized captures", () => {
  const viewport = { width: 180, height: 320 };
  const frame = createCanvas(180, 320);
  const ctx = frame.getContext("2d");
  const jpg = () => frame.toBuffer("image/jpeg");
  assert.equal(hasCameraPicture(jpg(), viewport), false);
  ctx.fillStyle = "#1aa3ee";
  ctx.fillRect(0, 0, 180, 320);
  assert.equal(hasCameraPicture(jpg(), viewport), false);
  ctx.fillStyle = "#ffeeb0";
  ctx.fillRect(30, 50, 80, 110);
  assert.equal(hasCameraPicture(jpg(), viewport), true);
  assert.equal(hasCameraPicture(jpg(), { width: 720, height: 1280 }), false);
  assert.equal(hasCameraPicture(Buffer.alloc(0), viewport), false);
});

for (const fps of [30, 60]) {
  test(`stereo during loss, continuous edges and clean return at ${fps} fps`, () => {
    const sound = tideSound();
    const game = Buffer.alloc((48000 * 4) / fps);
    for (let i = 0; i < game.length; i += 4) {
      game.writeInt16LE(3260, i);
      game.writeInt16LE(-1100, i + 2);
    }
    assert.equal(sound(game, false), game);
    const silent = Buffer.alloc(game.length);
    let previous = [3260, -1100],
      peak = 0,
      step = 0,
      stereo = 0;
    for (let i = 0; i < 6 * fps; i++) {
      const missing = i < fps || (i >= fps * 1.5 && i < fps * 3);
      const output = sound(missing ? silent : game, missing);
      assert.equal(output.length, game.length);
      let power = 0;
      for (let j = 0; j < output.length; j += 4) {
        const l = output.readInt16LE(j),
          r = output.readInt16LE(j + 2);
        step = Math.max(
          step,
          Math.abs(l - previous[0]),
          Math.abs(r - previous[1]),
        );
        peak = Math.max(peak, Math.abs(l), Math.abs(r));
        power += l * l + r * r;
        if (missing && l !== r) stereo++;
        previous = [l, r];
      }
      assert.ok(power > 0);
    }
    assert.ok(peak < 9000);
    assert.ok(step < 500, String(step));
    assert.ok(stereo > 96000);
    assert.equal(sound(game, false), game);
  });

  test(`repeated losses blend without restarting the video at ${fps} fps`, async (t) => {
    const canvas = createCanvas(72, 128),
      ctx = canvas.getContext("2d"),
      image = new Image();
    function picture(color) {
      ctx.fillStyle = color;
      ctx.fillRect(0, 0, 72, 128);
      return canvas.toBuffer("image/jpeg");
    }
    const game = picture("orange"),
      standby = picture("navy");
    const ripple = tidePicture(fps);
    t.after(() => ripple.close());
    const send = async (target, missing) => {
      const packet = ripple.push(target, target, missing);
      await sleep(1000 / fps);
      return packet;
    };
    let count = 0,
      blends = 0;
    for (const [duration, missing] of [
      [0.4, false],
      [1, true],
      [0.4, false],
      [1, true],
      [1.2, false],
    ]) {
      const target = missing ? standby : game;
      for (let i = 0; i < duration * fps; i++) {
        const packet = await send(target, missing);
        if (!packet) continue;
        count++;
        if (packet.picture !== game && packet.picture !== standby) {
          blends++;
          image.src = Buffer.from(packet.picture);
          assert.deepEqual([image.width, image.height], [72, 128]);
        }
        if (i >= fps + Math.ceil(fps * 0.25)) assert.equal(packet.picture, target);
        assert.equal(packet.pcm, packet.target);
      }
    }
    let packet;
    while ((packet = ripple.flush())) {
      assert.equal(packet.picture, game);
      count++;
    }
    assert.equal(count, 4 * fps);
    assert.ok(blends > fps * 2);
  });
}
