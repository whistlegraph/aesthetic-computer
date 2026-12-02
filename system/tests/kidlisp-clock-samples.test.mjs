import assert from "node:assert/strict";
import test from "node:test";
import { KidLisp } from "../public/aesthetic.computer/lib/kidlisp.mjs";

test("a pending sample sounds once per slot and completing the lookup plays nothing", async () => {
  const player = new KidLisp();
  let time = 0, reads = 0, resolve;
  player._now = () => time;
  const recording = new Promise(done => { resolve = done; });
  const events = [];
  const api = {
    sound: {
      enabled: () => true, freq: () => 440, sampleRate: 48000,
      synth: opts => events.push(["dud", opts.duration]),
      play: (id, opts) => events.push(["sample", id, opts.to]),
      registerSample: id => events.push(["register", id]),
    },
    store: { retrieve() { reads++; return recording; } },
  };
  player.evaluate(player.parse('(clock "{sample}4a.")'), api);
  time = 200;
  player.updateMelodies(api);
  time = 500;
  player.updateMelodies(api);
  assert.deepEqual(events, [["dud", 0.035], ["dud", 0.035]]);
  assert.equal(reads, 1);
  resolve({ id: "mic", data: new Float32Array(48000), sampleRate: 48000 });
  await new Promise(done => setImmediate(done));
  assert.deepEqual(events.slice(2), [["register", "mic"]]);
  time = 3490; // Waking up near the end of a slot must not crowd the next hit.
  player.updateMelodies(api);
  assert.deepEqual(events.slice(3), []);
  time = 3500;
  player.updateMelodies(api);
  assert.deepEqual(events.slice(3), [["sample", "mic", 0.5]]);
});

test("a nested score, parallel parts and section changes share the clock timeline", () => {
  const player = new KidLisp();
  const piece = player.module('(clock "{sing:A}4a.")');
  let time = 0;
  player._now = () => time;
  const heard = [];
  const api = {
    sound: { enabled: () => true, freq: () => 440, synth: () => {} },
    speak(glyph, voice, mode, opts) { if (!opts.preloadOnly) heard.push([glyph, opts.mood, opts.singMidi, opts.singMilliseconds]); },
  };
  player.evaluate(player.parse('(clock (if 1 "{sing:8:curious}4a." else "c") "4c." ">" "{sing:A}4a." "4d.")'), api);
  for (time of [100, 500, 990, 1000]) piece.sim(api);
  assert.deepEqual(heard, [["8", "curious", 69, 500], ["A", "plain", 69, 500], ["8", "curious", 69, 500]]);
});
