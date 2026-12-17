// 🐇 Jumps are heard: everyone else's in the game where they jump (sfx.mjs otherHops), and every actor's in a film (sound.mjs hup and scuff).
import test from 'node:test';
import assert from 'node:assert/strict';
import { Sfx } from '../sfx.mjs';
import { hup, scuff } from '../film/sound.mjs';

const body = (over) => ({ alive: true, x: 1, y: 1.7, z: 2, vy: 0, onGround: true, ...over });

test('a body seen on the ground and then going up off it hops where it is; yours, a step off an edge and a bike do not', () => {
  const heard = [], ears = { hop: (at) => heard.push(at) };
  const hops = (players, seat = 0) => Sfx.prototype.otherHops.call(ears, players, seat);
  hops([body(), body(), body({ bike: true }), body()]);
  hops([body({ onGround: false, vy: 6 }), body({ onGround: false, vy: 6, x: 4 }), body({ bike: true, onGround: false, vy: 6 }), body({ onGround: false, vy: -2 })]);
  assert.deepEqual(heard, [{ x: 4, y: 1.7, z: 2 }]); // (seat 0 is yours; seat 3 stepped off, falling; seat 2 is on a bike)
  hops([body(), body({ onGround: false, vy: 3 })]);
  assert.equal(heard.length, 1); // (still in the air from the jump: one hop a jump)
  hops([body(), body({ onGround: true })]);
  hops([body(), body({ onGround: false, vy: 5 })]);
  assert.equal(heard.length, 2); // (down again, and up again: the next jump)
  hops([body(), body({onGround:false, swimming:true})]);
  hops([body(), body({onGround:false, vy:6})]);
  assert.equal(heard.length, 2); // the stroke out of the water already has a splash
  hops(null);
  hops([body(), body({ onGround: false, vy: 6 })]);
  assert.equal(heard.length, 2); // (nothing seen on the ground since the room went: not a jump)
});

test('a second jump sounds once at the jumper, even if both presses arrive together', () => {
  const heard = [], ears = { hop() {}, doubleJump: at => heard.push(at) };
  const watch = p => Sfx.prototype.otherHops.call(ears, [p, p], 0);
  const airborne = body({ onGround: false, vy: 9, airJump: true });
  const second = { ...airborne, airJump: false, y: 3.2 };
  watch(second); // Joining while someone is already in flight.
  watch(body());
  watch(airborne);
  watch({ ...airborne, vy: -6 });
  watch(second);
  watch({ ...second, vy: -2 });
  assert.deepEqual(heard, [{ x: 1, y: 3.2, z: 2 }]);
  watch(body());
  watch(second);
  watch(body());
  watch(airborne);
  watch({ ...airborne, airJump: undefined, footTrick: 'wall run' });
  assert.equal(heard.length, 2);
});

test("a film's jump is a short voiced hup and a shorter scuff, both quick to start and gone in a tenth of a second or so", () => {
  const h = hup(), s = scuff(), level = (x, from, to) => Math.sqrt(x.slice(from, to).reduce((a, v) => a + v * v, 0) / (to - from));
  const SR = 48000;
  assert.ok(h.length < SR * 0.15 && s.length < SR * 0.1);
  assert.ok(h.every(Number.isFinite) && s.every(Number.isFinite));
  assert.ok(level(h, 0, SR * 0.04) > 4 * level(h, SR * 0.1, h.length), 'the hup is over by a tenth of a second');
  assert.ok(level(s, 0, SR * 0.03) > 4 * level(s, SR * 0.06, s.length), 'the scuff is over sooner');
  assert.notDeepEqual(hup(3), hup(4)); // (each jump in a take a little different)
});
