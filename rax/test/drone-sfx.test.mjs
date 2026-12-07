import test from 'node:test';
import assert from 'node:assert/strict';
import { LINES, droneState, nextLine, wish, humOf, segmentsOf, renderLine, renderPhones, seedOf } from '../drone-sfx.mjs';
import { schemeHeadline } from '../scheme-line.mjs';

test('a practice drone says the run\'s phase, then how it ended; the others whether they follow', () => {
  for (const phase of ['approach', 'giving', 'resupply', 'positioning', 'rebuild', 'attack']) {
    assert.equal(droneState('practice-drone', {}, { phase }), phase);
    assert.ok(LINES[phase], phase);
    assert.ok(schemeHeadline({ phase, name: 'Drone', weapon: 'SMG' }).phase); // (the HUD's line knows the same phases)
  }
  assert.equal(droneState('practice-drone', {}, { phase: 'victory' }), 'won');
  assert.equal(droneState('practice-drone', {}, { phase: 'something new' }), null);
  assert.equal(droneState('practice-drone', {}, null, 'failed'), 'lost');
  assert.equal(droneState('practice-drone', {}, null, 'won'), 'won');
  assert.equal(droneState('practice-drone', {}, null, 'interrupted'), null);
  assert.equal(droneState('friendly-drone', {}), 'follow');
  assert.equal(droneState('eye', { following: true }), 'follow');
  assert.equal(droneState('eye', { following: false }), 'fly');
  assert.equal(droneState('eye', { following: true, gone: true }), 'home');
});

test('one line a drone every 3 s, never while another talks, and an old wish is dropped', () => {
  const v = {};
  assert.equal(nextLine(v, 'approach', 0), 'approach');
  assert.equal(nextLine(v, 'approach', 100), null); // (no change, nothing to say)
  assert.equal(nextLine(v, 'giving', 700), null); // (too soon)
  assert.equal(nextLine(v, 'positioning', 1700), null);
  assert.equal(nextLine(v, 'attack', 2700), null);
  assert.equal(nextLine(v, 'attack', 3000), 'attack'); // (the latest, once it may)
  assert.equal(nextLine(v, 'attack', 9000), null);
  // Another drone is talking until 12 s: it waits, and says it after.
  assert.equal(nextLine(v, 'rebuild', 10000, 12000), null);
  assert.equal(nextLine(v, 'rebuild', 11999, 12000), null);
  assert.equal(nextLine(v, 'rebuild', 12000, 12000), 'rebuild');
  // A wish nobody could hear for 4 s is forgotten.
  assert.equal(nextLine(v, 'attack', 20000, 30000), null);
  assert.equal(nextLine(v, 'attack', 24001, 0), null);
  assert.equal(v.want, null);
  // Something that happens to it is a wish too; a word it has no line for is not.
  wish(v, 'hurt', 40000); wish(v, 'nonsense', 40001);
  assert.equal(nextLine(v, 'attack', 40002), 'hurt');
  // A state with nothing to say says nothing.
  const quiet = {};
  assert.equal(nextLine(quiet, null, 0), null);
});

test('the rotors\' numbers are finite whatever they are given, silent by 30 m, higher and louder at work', () => {
  const bad = [NaN, Infinity, -Infinity, undefined, 1e40, -1e40, 0, 5];
  for (const speed of bad) for (const climb of bad) for (const away of bad) for (const distance of bad) {
    const h = humOf({ speed, climb, away, distance, hurt: speed, seed: climb });
    for (const [k, value] of Object.entries(h)) assert.ok(Number.isFinite(value) && Number.isFinite(Math.fround(value)), `${k} ${value}`);
    assert.ok(h.gain >= 0 && h.gain <= .15 && h.pitch >= 40 && h.pitch <= 600);
  }
  assert.equal(humOf({ distance: 30 }).gain, 0);
  assert.equal(humOf({ distance: 30 }).wash, 0);
  assert.equal(humOf({ distance: NaN }).gain, 0);
  const hover = humOf({ distance: 2 }), fast = humOf({ distance: 2, speed: 14 }), up = humOf({ distance: 2, climb: 5 });
  assert.ok(fast.pitch > hover.pitch && fast.gain > hover.gain && up.pitch > hover.pitch && up.gain > hover.gain);
  // It bends as it passes: higher coming, lower going.
  assert.ok(humOf({ away: -12 }).pitch > humOf({}).pitch && humOf({ away: 12 }).pitch < humOf({}).pitch);
  assert.ok(humOf({ distance: 2, talking: true }).gain < hover.gain);
  assert.ok(seedOf('eye:a') >= 0 && seedOf('eye:a') <= 1 && seedOf('eye:a') !== seedOf('eye:b'));
});

test('every line is spoken: finite, not clipping, not silent, under a second and a quarter', () => {
  const rate = 24000;
  for (const [key, [words, phones]] of Object.entries(LINES)) {
    assert.ok(words && phones, key);
    for (const s of segmentsOf(phones)) assert.ok(s.d > 0 && s.f.length >= 3 && Number.isFinite(s.p), key);
    const x = renderLine(key, rate);
    let peak = 0, sum = 0;
    for (const v of x) { assert.ok(Number.isFinite(v), key); peak = Math.max(peak, Math.abs(v)); sum += v * v; }
    assert.ok(peak <= .95 && peak >= .5, `${key} peak ${peak}`);
    assert.ok(Math.sqrt(sum / x.length) > .06, `${key} rms`);
    assert.ok(x.length / rate < 1.25, `${key} ${x.length / rate}s`);
    assert.deepEqual(renderLine(key, rate), x); // (the same every time)
  }
});

test('a vowel has its resonances where its mouth puts them', () => {
  const rate = 24000, scale = 1.22;
  const power = (x, f) => { let re = 0, im = 0; const from = Math.floor(rate * .2), to = Math.floor(rate * .4); for (let i = from; i < to; i++) { re += x[i] * Math.cos(2 * Math.PI * f * i / rate); im += x[i] * Math.sin(2 * Math.PI * f * i / rate); } return re * re + im * im; };
  const around = (x, f) => { let s = 0; for (let g = f - 160; g <= f + 160; g += 20) s += power(x, g); return s; };
  const ee = renderPhones('iy iy iy iy', rate, { chirp: 0, pitch: 130 }), oo = renderPhones('uw uw uw uw', rate, { chirp: 0, pitch: 130 }), a = renderPhones('ae ae ae ae', rate, { chirp: 0, pitch: 130 });
  // `ee` is bright near 2.8 kHz where `oo` is dark; `oo` has its second resonance near 1.06 kHz where `ee` has none.
  assert.ok(around(ee, 2290 * scale) > 20 * around(oo, 2290 * scale));
  assert.ok(around(oo, 870 * scale) > 4 * around(ee, 870 * scale));
  // `a` (as in ammo) has its first resonance near 800 Hz, over what is between its first and second.
  assert.ok(around(a, 660 * scale) > 10 * around(a, 1400));
  assert.ok(around(a, 1720 * scale) > 2 * around(a, 1400));
});
