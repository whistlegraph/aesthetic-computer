import assert from "node:assert/strict";
import test from "node:test";
import { UiHrtf } from "../system/public/aesthetic.computer/lib/sound/ui-hrtf.mjs";
import { chatHit } from "../system/public/aesthetic.computer/lib/sound/chat-hit.mjs";
import Synth from "../system/public/aesthetic.computer/lib/sound/synth.mjs";

for (const rate of [44100, 48000, 96000]) {
  test(`UI impulse mirrors both ears and drains at ${rate} Hz`, () => {
    function impulse(pan) {
      const filter = new UiHrtf(rate, pan, 440, () => 0.5);
      const length = Math.ceil(rate * 0.3);
      const channels = [new Float32Array(length), new Float32Array(length)];
      for (let i = 0; i < length; i++) filter.mix(i === 0 ? 1 : 0, ...channels, i);
      assert.equal(filter.tail, 0);
      return channels;
    }
    const [far, near] = impulse(1);
    const [left, right] = impulse(-1);
    assert.deepEqual(far, right);
    assert.deepEqual(near, left);
    const peak = ear => Math.max(...ear.map(Math.abs));
    assert.ok(peak(near) > peak(far));
    assert.ok(near.map(Math.abs).indexOf(peak(near)) < far.map(Math.abs).indexOf(peak(far)));
    assert.ok(near.subarray(Math.ceil(rate * 0.035), Math.ceil(rate * 0.09)).some(x => Math.abs(x) > 1e-6));
    assert.equal(near.at(-1), 0);
  });
}

test("punctuation articulates the same chat sample within a narrow pitch range", () => {
  const plain = chatHit("hi");
  const question = chatHit("hi？ ");
  const accent = chatHit("hi!");
  const trailing = chatHit("hi…");
  assert.ok(question.speed > accent.speed && accent.speed > plain.speed && plain.speed > trailing.speed);
  assert.ok(accent.decay > plain.decay && plain.decay > trailing.decay);
  assert.ok(chatHit("a".repeat(80)).decay < plain.decay);
  assert.ok(trailing.attack > accent.attack && trailing.volume < accent.volume);
  assert.equal(chatHit(undefined).ui, true);
  assert.ok(accent.body.cutoff > plain.body.cutoff && plain.body.cutoff > trailing.body.cutoff);
  assert.ok(trailing.body.ring > accent.body.ring);
  const played = chatHit("", { tone: 523.25, pan: -0.5, strength: 0.4 });
  assert.ok(Math.abs(played.body.hz - 523.25) < 6 && played.volume < plain.volume);
  assert.equal(played.pan, -0.5);
});

test("the one-shot chat envelope damps the tail of the played sample", () => {
  globalThis.sampleRate = 44100;
  const buffer = { channels: [new Float32Array(1000).fill(1)], length: 1000 };
  function tail(uiEnvelope) {
    const voice = new Synth({ type: "sample", id: 1, volume: 1, pan: 0,
      duration: 1000, attack: 1, decay: 800,
      options: { buffer, uiEnvelope, startSample: 0, endSample: 999, speed: 1 } });
    for (let i = 0; i < 900; i++) voice.next();
    return voice.next();
  }
  assert.equal(tail(false), 1);
  assert.ok(Math.abs(tail(true) - 0.125) < 0.0001);
});

test("UI depth and elevation change the response, and resonant hits have headroom", () => {
  function render(height, depth) {
    const positions = [0.5, height, depth];
    const h = new UiHrtf(48000, 1, 440, () => positions.shift());
    const left = new Float32Array(12000), right = new Float32Array(12000);
    for (let i = 0; i < left.length; i++) h.mix(i < 4800 ? Math.sin(i * 2 * Math.PI * 440 / 48000) * 2 : 0, left, right, i);
    assert.ok(right.every(x => Number.isFinite(x) && Math.abs(x) <= 0.36));
    assert.ok(right.subarray(6500, 7500).some(x => Math.abs(x) > 0.001));
    return right;
  }
  assert.notDeepEqual(render(0, 0), render(1, 0));
  assert.notDeepEqual(render(0, 0), render(0, 1));
});

test("Clock and pieces share numbered GM voices, volume and section grammar", async () => {
  const { parseClockMelody } = await import("../system/public/aesthetic.computer/lib/melody-parser.mjs");
  const score = parseClockMelody("{13:0.4}ceg df{triangle}a > {gm1}c{128}g");
  const [first, second] = score.sequences;
  assert.deepEqual(first.tracks.map(t => t.map(n => n.waveType)), [["gm13","gm13","gm13"], ["gm13","gm13","triangle"]]);
  assert.equal(first.tracks[1][0].volume, 0.4);
  assert.deepEqual(second.tracks[0].map(n => n.waveType), ["gm1","gm128"]);
  const [legacy] = parseClockMelody("{square:0.2}c{1}d{129}e").tracks;
  assert.deepEqual(legacy.map(n => [n.waveType, n.volume]), [["square",0.2],["square",1],["square",1]]);
});

test("a GM voice transposes a decoded Notepat root and stops at note-off", () => {
  globalThis.sampleRate = 48000;
  const data = Float32Array.from({ length: 2048 }, (_, i) => Math.sin(i * Math.PI / 24));
  const voice = new Synth({ type: "gm", id: 1, volume: 1, pan: 0, duration: Infinity, attack: 0, decay: 0,
    options: { samples: data, rootHz: 440, tone: 880 } });
  for (let i = 0; i < 64; i++) assert.ok(Math.abs(voice.next() - data[i * 2]) < 1e-6);
  voice.kill(0.005);
  for (let i = 0; i < 512; i++) voice.next();
  assert.equal(voice.playing, false);
});
