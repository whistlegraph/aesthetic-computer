import test from 'node:test';
import assert from 'node:assert/strict';
import { Gore, MAX_EVENTS, pickGoreSounds } from '../gore.mjs';

const body = { x: 0, base: 0, z: 0, yaw: 0, pitch: 0, vx: 0, vy: 0, vz: 0 };
// (Stepped over a floor in a walled room 8 m to a side; everything heard is kept.)
function run(gore, seconds) {
  const heard = [];
  for (let t = 0; t < seconds; t += 1 / 60) { gore.step(1 / 60, [], 8); heard.push(...gore.takeEvents()); }
  return heard;
}
const count = (events, kind) => events.filter((e) => e.kind === kind).length;

test('a blast is heard: the burst at once, then each piece landing, quieter bounces after, and drops', () => {
  const gore = new Gore();
  gore.gib({ seat: 2, kind: 'blast', dir: { x: 0, y: 0.3, z: 1 }, hit: { x: 0, y: 0.5, z: -0.5 } }, body);
  const first = gore.takeEvents();
  assert.equal(count(first, 'burst'), 1);
  assert.equal(count(first, 'spurt'), 1);
  assert.equal(gore.takeEvents().length, 0, 'taken once');
  const heard = run(gore, 6);
  const lands = heard.filter((e) => e.kind === 'land');
  assert.ok(lands.length >= gore.gibs.length, `every piece lands (${lands.length} landings of ${gore.gibs.length} pieces)`);
  assert.ok(lands.some((e) => e.bounce > 0), 'and bounces');
  assert.ok(lands.every((e) => Number.isFinite(e.speed) && e.speed > 0.8 && e.size > 0 && Number.isFinite(e.at.y)));
  assert.ok(count(heard, 'patter') > 10, 'the blood is heard landing');
});

test('a body a round ends thuds on the floor once, and a neck that spurts is heard beat by beat', () => {
  const gore = new Gore();
  gore.gib({ seat: 1, kind: 'shot', zone: 'head', dir: { x: 0, y: 0, z: 1 }, hit: { x: 0, y: 1.6, z: 0 } }, body);
  gore.takeEvents();
  const heard = run(gore, 4);
  assert.equal(heard.filter((e) => e.kind === 'land' && e.size === 1.8).length, 1, 'the body, once');
  const spurts = count(heard, 'spurt');
  assert.ok(spurts >= 3 && spurts <= 6, `a few heartbeats (${spurts})`);
});

test('a firework goes out all round, then everything falls: nothing floats, pieces rest on the floor', () => {
  const gore = new Gore();
  gore.firework({ x: 0, y: 4, z: 0 }, { count: 12, blood: 32, speed: 8, parts: ['bit0', 'bit1', 'bit2'] });
  assert.equal(gore.gibs.length, 12);
  assert.equal(gore.drops.length, 32);
  assert.deepEqual(gore.takeEvents().map((e) => e.kind), ['burst', 'spurt']);
  // Round: as many go up as down, and the throws' middle is near nothing.
  const ups = gore.gibs.filter((g) => g.vel.y > 0).length;
  assert.equal(ups, 6);
  const mean = gore.gibs.reduce((m, g) => ({ x: m.x + g.vel.x / 12, y: m.y + g.vel.y / 12, z: m.z + g.vel.z / 12 }), { x: 0, y: 0, z: 0 });
  assert.ok(Math.hypot(mean.x, mean.y, mean.z) < 2.5, 'no lean without a round');
  assert.ok(gore.gibs.every((g) => Math.hypot(g.vel.x, g.vel.y, g.vel.z) >= 5.9), 'fast');
  let top = 0;
  for (let t = 0; t < 1; t += 1 / 60) { gore.step(1 / 60, [], 8); top = Math.max(top, ...gore.gibs.map((g) => g.at.y)); }
  assert.ok(top < 8, `gravity has them (highest ${top.toFixed(1)} m)`);
  assert.ok(gore.drops.length <= 32 + 12 * 12, 'short streams');
  run(gore, 3.5);
  assert.ok(gore.gibs.every((g) => g.at.y < 0.5 && g.at.y >= -0.1), 'all on the floor');
  assert.ok(gore.splats.length > 3, 'stained');
  run(gore, 1);
  assert.equal(gore.gibs.length, 0, 'and gone after five seconds');
});

test('no more than MAX_EVENTS wait unheard, and a burst is never the one left out', () => {
  const gore = new Gore();
  for (let k = 0; k < MAX_EVENTS + 30; k++) gore.hear('patter', { x: 0, y: 0, z: 0 }, 3);
  assert.equal(gore.events.length, MAX_EVENTS);
  gore.hear('burst', { x: 1, y: 2, z: 3 }, 0, 1);
  assert.equal(gore.events.length, MAX_EVENTS);
  assert.equal(gore.events.at(-1).kind, 'burst');
});

test('of a frame\'s events six are played: bursts, then the hardest landings, and two drops at most', () => {
  const at = { x: 0, y: 0, z: 0 };
  const events = [
    ...Array.from({ length: 20 }, (_, k) => ({ kind: 'patter', at, speed: k, size: 1, bounce: 0 })),
    ...Array.from({ length: 9 }, (_, k) => ({ kind: 'land', at, speed: 1 + k, size: 1, bounce: 0 })),
    { kind: 'land', at, speed: 30, size: 1, bounce: 6 }, // (fast, but its sixth bounce)
    { kind: 'burst', at, speed: 0, size: 1, bounce: 0 },
  ];
  const picked = pickGoreSounds(events, 6);
  assert.equal(picked.length, 6);
  assert.equal(picked[0].kind, 'burst');
  assert.deepEqual(picked.slice(1).map((e) => e.speed), [9, 8, 7, 6, 5]);
  const drops = pickGoreSounds(events.filter((e) => e.kind === 'patter'), 6);
  assert.deepEqual(drops.map((e) => e.speed), [19, 18]);
  assert.deepEqual(pickGoreSounds([], 6), []);
});
