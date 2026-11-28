// 🔊 Smash, as numbers: what one blow, one gib and one blast come to before
// any of it is played. No page, no AudioContext.
import test from 'node:test';
import assert from 'node:assert/strict';
import { bodyOf, strike, pulse, levelOf } from '../smash-sfx.mjs';
import { smash, SCENES, MATERIALS, kinneyGraham } from '../smash.mjs';

const rand = (seed) => () => ((seed = (seed * 1664525 + 1013904223) >>> 0) / 2 ** 32);

test('a shard of glass on concrete rings in the kilohertz and clicks', () => {
  const s = strike({ body: bodyOf({ material: 'glass', shape: 'plate', size: [.08, .06, .004] }), on: 'concrete', speed: 4 });
  assert.ok(s.modes.length >= 3);
  assert.ok(s.modes[0].f > 1500 && s.modes[0].f < 17000, `first mode ${s.modes[0].f}`);
  assert.ok(s.touch < 2e-4, `touch ${s.touch}`);
  assert.ok(s.click.level > 0 && s.click.level <= 1);
});

test('the same shard on dirt touches far longer and rings less', () => {
  const body = () => bodyOf({ material: 'glass', shape: 'plate', size: [.08, .06, .004] });
  const hard = strike({ body: body(), on: 'concrete', speed: 4 }), soft = strike({ body: body(), on: 'dirt', speed: 4 });
  assert.ok(soft.touch > 5 * hard.touch);
  assert.ok((soft.modes[0]?.level ?? 0) < hard.modes[0].level);
});

test('flesh slaps and bone knocks', () => {
  const flesh = strike({ body: bodyOf({ material: 'flesh', size: [.2, .12, .12] }), on: 'concrete', speed: 5 });
  const bone = strike({ body: bodyOf({ material: 'bone', size: [.2, .03, .03] }), on: 'concrete', speed: 5 });
  assert.ok(flesh.touch > 10 * bone.touch, 'flesh is in touch far longer');
  assert.ok(bone.modes.length > 0 && bone.modes.every((m) => m.tau < .05), 'bone rings briefly');
  assert.ok(flesh.modes.every((m) => m.tau < .01), 'flesh does not ring');
});

test('a body sounds like itself each time it lands', () => {
  const drum = bodyOf({ material: 'steel', shape: 'shell', size: [.58, .88, .58], thick: .0009 });
  const a = strike({ body: drum, speed: 3 }), b = strike({ body: drum, speed: 6 });
  assert.deepEqual(a.modes.map((m) => Math.round(m.f)).sort(), b.modes.map((m) => Math.round(m.f)).sort());
  assert.ok(b.modes[0].level >= a.modes[0].level, 'harder is no quieter');
});

test('every level is between nothing and full', () => {
  for (const material of Object.keys(MATERIALS)) for (const shape of ['plate', 'block', 'shell']) {
    const s = strike({ body: bodyOf({ material, shape, size: [.3, .2, .01], thick: .003 }), speed: 8 });
    for (const m of s.modes) assert.ok(Number.isFinite(m.f) && m.level >= 0 && m.level <= 1 && m.tau > 0, `${material} ${shape}`);
  }
  assert.equal(levelOf(1e9), 1);
});

test('a blast is a jump, then a fall under nothing, and a microphone flattens it', () => {
  const near = pulse(.5, 5), shot = pulse(.001, 20), cap = pulse(1e-6, 20);
  assert.ok(near.clipped && near.samples[0] > .99, 'half a kilo at five metres is past the microphone');
  assert.ok(shot.clipped, 'so is a gram at twenty: a gunshot is 146 dB there');
  assert.ok(!cap.clipped && cap.samples[0] < .99, 'a milligram at twenty is not');
  assert.ok(Math.min(...near.samples) < 0, 'the suction is in it');
  assert.ok(near.samples.every(Number.isFinite));
  assert.ok(Math.abs(near.peakPa - kinneyGraham(.5, 5).peak) < 1);
});

test('a scene broken twice with one seed breaks the same', () => {
  const run = () => smash(SCENES.yard(rand(3)), { kg: 3, seed: 2, seconds: 1.5 });
  const a = run(), b = run();
  assert.equal(a.events.length, b.events.length);
  assert.equal(a.bodies.length, b.bodies.length);
  assert.ok(a.log.broken.length > 5 && a.events.every((e) => Number.isFinite(e.t)));
});

test('the armoury goes off on its beat, and throws again what had landed', () => {
  const r = smash(SCENES.armoury(rand(5), { beat: .25, seconds: 3 }), { kg: 1, seed: 1, seconds: 5 });
  assert.ok(r.blasts.length >= 4);
  for (const b of r.blasts.slice(1)) { const step = (b.t - .35) / .25; assert.ok(Math.abs(step - Math.round(step)) < .08, `a blast at ${b.t}`); }
  assert.ok(r.log.thrownAgain > 100);
});
