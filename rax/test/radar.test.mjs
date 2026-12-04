// 📡 The wrist radar's face (hud.mjs wristRadar): its blink, its tiers, and what it shows.
import test from 'node:test';
import assert from 'node:assert/strict';
import { RADAR, RADAR_TIERS, radarBlinkHz, radarDetail, wristRadar } from '../hud.mjs';

const model = (build) => { const out = []; build({ tri: (a, b, c, ink) => out.push({ a, b, c, ink }) }); return out; };
const tierOf = (kind) => ({ head: 'fodder', anvil: 'tough', bishop: 'elite', molar: 'boss' })[kind] || 'fodder';
const face = (heads, time = 0, more = {}) => wristRadar(model, { heads, players: [], items: [], ...more }, { at: { x: 0, z: 0 }, ahead: { x: 0, z: -1 }, right: { x: 1, z: 0 }, time, tierOf });
const head = (x, z, kind = 'head') => [0, x, 1.6, z, 0, kind];

test('a blip blinks faster as it closes: none past NEAR, 6 at its edge, about 16 at the wearer', () => {
  assert.equal(radarBlinkHz(null), 0);
  assert.equal(radarBlinkHz(RADAR.near + 1), 0);
  assert.ok(Math.abs(radarBlinkHz(RADAR.near - 1e-9) - 6) < 0.01);
  assert.ok(Math.abs(radarBlinkHz(0) - 16) < 0.01);
  for (let d = RADAR.near - 0.5; d > 0; d -= 0.5) assert.ok(radarBlinkHz(d) > radarBlinkHz(d + 0.5));
});

test('the face is cut finer as it is wider on the screen, and holds its tier near an edge', () => {
  assert.equal(radarDetail(20), 0);
  assert.equal(radarDetail(80), 1);
  assert.equal(radarDetail(300), 2);
  const edge = RADAR_TIERS[0].below;
  assert.equal(radarDetail(edge + 2, 0), 0); // (just past the edge, coming up: kept)
  assert.equal(radarDetail(edge - 2, 1), 1); // (just under it, coming down: kept)
  assert.equal(radarDetail(edge * 1.3, 0), 1);
});

test('a calm board is a quiet face: no enemy, no lit rim', () => {
  const { nearest, marks } = face([]);
  assert.equal(nearest, null);
  const lit = marks.filter((t) => t.a[2] === -0.0002);
  assert.equal(lit.length, 0);
});

test('an enemy lights the rim its way; a near one comes in as a blip and blinks', () => {
  const { nearest, marks } = face([head(0, -3)]); // (3 m ahead)
  assert.equal(nearest, 3);
  const lit = marks.filter((t) => t.a[2] === -0.0002);
  assert.ok(lit.length > 0);
  const up = lit.reduce((s, t) => s + t.a[1], 0) / lit.length;
  assert.ok(up > RADAR.r * 0.5, 'the light is up the face, ahead');
  const blipAt = (time) => face([head(0, -3)], time).marks.filter((t) => t.a[2] === -0.0006);
  const on = blipAt(0), off = blipAt(0.5 / radarBlinkHz(3) + 0.001);
  assert.ok(on.length && off.length, 'its off beat is still a mark');
  assert.notEqual(on[0].ink, off[0].ink);
  assert.ok(on[0].a[1] > 0 && on[0].a[1] < RADAR.r * 0.84, 'in off the rim, ahead');
});

test('an elite or a boss far off keeps a notch on the rim; a far fodder only its glow', () => {
  const notches = (kind) => face([head(0, -25, kind)]).marks.filter((t) => t.a[2] === -0.0005).length;
  assert.equal(notches('head'), 0);
  assert.equal(notches('bishop'), 1);
  assert.equal(notches('molar'), 1);
});
