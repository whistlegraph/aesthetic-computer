import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { HZ, CFG, move, spawn } from '../world.mjs';
import { rackFor, wingsFor } from '../armory.mjs';
import { STAGE } from '../world.mjs';
import { WINGS, FLUTTER, flapLift, flutterLevel } from '../wings.mjs';

const bagOf = () => wingsFor(STAGE)[0];
const [gunOf] = rackFor('lobby');
const body = (over) => ({ ...spawn(0), x: 0, z: 0, yaw: 0, ...over });
const walk = (p, cmd = {}) => move(p, { yaw: 0, fwd: 0, right: 0, buttons: 0, ...cmd }, [], 0, [], false, null, 128);
const until = (p, done, cmd) => { for (let n = 0; n < HZ * 4 && !done(p); n++) p = walk(p, cmd); return p; };

// One body in a room with a gun and a bag lying apart, walked over both.
function geared() {
  const m = new Match(), seat = m.join();
  const gun = { ...gunOf, x: -3, z: 0 }, bag = { ...bagOf(), x: 3, z: 0 };
  m.setObjects([gun, bag]);
  const stand = (x) => { Object.assign(m.seats[seat].player, { x, z: 0, yaw: 0, pitch: 0 }); for (let k = 0; k < HZ / 4; k++) m.step(); };
  stand(-3);
  stand(3);
  return { m, seat, stand, gun: m.items.get(gun.id), bag: m.items.get(bag.id) };
}
const drop = (m, seat) => { m.input(seat, [{ seq: m.seats[seat].ack + 1, fwd: 0, right: 0, yaw: 0, pitch: 0, drop: true }]); m.step(); };

test('the bag goes on the back while a gun stays in the hand', () => {
  const { m, seat, gun, bag } = geared();
  assert.equal(m.held(seat), gun);
  assert.equal(m.worn(seat), bag);
  assert.equal(m.seats[seat].player.wings, WINGS.hp);
  const it = m.snapshot().items.find((i) => i.id === bag.id);
  assert.deepEqual([it.wearer, it.hp, it.holder], [seat, WINGS.hp, -1]);
});

test('X drops the gun first, then the bag', () => {
  const { m, seat, gun, bag } = geared();
  drop(m, seat);
  assert.equal(gun.holder, -1);
  assert.equal(m.worn(seat), bag, 'still on the back');
  drop(m, seat);
  assert.equal(m.worn(seat), null);
  assert.equal(bag.wearer, -1);
  assert.equal(m.seats[seat].player.wings, undefined);
  drop(m, seat); // (nothing left: nothing happens)
  assert.equal(m.events.filter((e) => e.type === 'drop').length, 2);
});

// A jump with the bag on, `plan(t)` giving the buttons each step after: how high it went, how long up and how long down.
function flight(wings, plan) {
  let p = walk(body(wings === undefined ? {} : { wings }), { buttons: 1 }), top = p.y, topT = 0, t = 1, was = 1;
  for (; t < HZ * 30 && !p.onGround; t++) {
    const b = plan(t, p);
    p = walk(p, { buttons: b, jumpPressed: !!(b & 1) && !(was & 1) });
    was = b;
    if (p.y > top) { top = p.y; topT = t; }
  }
  return { peak: top - CFG.eyeHeight, up: topT / HZ, down: (t - topT) / HZ };
}
const tap = (t) => (t % 27 < 3 && t < 27 * 6 ? 1 : 0); // (a press every 0.45 s, five of them)

test('a flap always lifts, each a bit less, five to a time in the air, given back on landing', () => {
  let p = until(walk(body({ wings: WINGS.hp }), { buttons: 1 }), (q) => q.vy < 0);
  const lifts = [];
  for (let k = 0; k < 6; k++) {
    const before = p.vy;
    p = walk(p, { buttons: 1, jumpPressed: true });
    lifts.push(p.vy - Math.max(before, WINGS.floor));
    p = until(walk(p), (q) => q.vy < 0);
  }
  for (let k = 0; k < 5; k++) assert.ok(Math.abs(lifts[k] - Math.min(flapLift({ wings: WINGS.hp }, k), WINGS.rise)) < 0.6, `flap ${k + 1}: ${lifts[k]}`);
  for (let k = 1; k < 5; k++) assert.ok(lifts[k] < lifts[k - 1], 'each a bit weaker');
  assert.ok(lifts[5] < 0, 'the sixth does nothing');
  // Pressed while still rising, it adds to the rise.
  const rising = walk(body({ wings: WINGS.hp }), { buttons: 1 });
  assert.ok(walk(rising, { buttons: 1, jumpPressed: true }).vy > rising.vy + 1);
  p = until(p, (q) => q.onGround);
  assert.equal(p.flaps, undefined);
  p = until(walk(p, { buttons: 1 }), (q) => q.vy < 0);
  assert.ok(walk(p, { buttons: 1, jumpPressed: true }).vy > 3, 'flaps again after landing');
  // Without wings there is one full second jump, even on the way down.
  const bare = until(walk(body(), { buttons: 1 }), (q) => q.vy < 0);
  const pressed = walk(bare, { buttons: 1, jumpPressed: true });
  assert.equal(pressed.vy, CFG.jumpVelocity - CFG.gravity / HZ);
  assert.equal(pressed.footBuffer, undefined);
  assert.equal(pressed.flaps, undefined);
});

test('easier to gain height than to lose it: five flaps climb far over a jump, and gliding down takes several times as long', () => {
  const jump = flight(undefined, () => 0), climb = flight(WINGS.hp, (t) => (t < 27 * 6 ? tap(t) : 1));
  assert.ok(climb.peak > jump.peak + 6, `${climb.peak.toFixed(1)} m against a jump's ${jump.peak.toFixed(1)}`);
  assert.ok(climb.down > climb.up * 3, `up ${climb.up.toFixed(1)} s, down ${climb.down.toFixed(1)} s`);
  assert.ok(flight(1, (t) => (t < 27 * 6 ? tap(t) : 1)).peak < climb.peak / 2, 'torn wings climb far less');
});

test('jump held while falling glides: the fall is held to a walk, a torn wing falls faster, and gliding gives a flap back', () => {
  const fall = (wings, buttons) => {
    let p = body({ y: 60, onGround: false, vy: 0, ...(wings === undefined ? {} : { wings }) }), most = 0;
    for (let n = 0; n < HZ * 3; n++) { p = walk(p, { buttons, fwd: 1 }); if (n > HZ * 1.2) most = Math.max(most, -p.vy); }
    return { most, p };
  };
  const glide = fall(WINGS.hp, 1);
  assert.ok(glide.most <= 1 + 1e-9 && glide.most > 0.5, `held near 1 m/s (${glide.most})`);
  assert.ok(glide.p.glide);
  assert.ok(Math.hypot(glide.p.vx, glide.p.vz) > 4, 'and carried on across');
  assert.ok(fall(WINGS.hp, 0).most > 10, 'let go, it falls');
  assert.ok(fall(undefined, 1).most > 20, 'no bag, no glide');
  const torn = fall(1, 1).most;
  assert.ok(torn > glide.most && torn <= 4 + 1e-9);
  assert.ok(fall(0, 1).most > 20, 'ruined: no glide');
  let p = body({ y: 60, onGround: false, vy: 0, wings: WINGS.hp, flaps: WINGS.lifts.length });
  for (let n = 0; n < HZ * (WINGS.refill + 1.2); n++) p = walk(p, { buttons: 1 });
  assert.equal(p.flaps, WINGS.lifts.length - 1);
});

test('the flutter is an envelope: a push at the start, decaying to the glide, faded on letting go, and weaker each time it is pressed again', () => {
  const hz = HZ, levels = [];
  let p = body({ y: 60, onGround: false, vy: -0.5, wings: WINGS.hp }), vys = [];
  for (let n = 0; n < hz * 1.5; n++) { p = walk(p, { buttons: 1, jumpPressed: n === 0 }); levels.push(flutterLevel(p, hz)); vys.push(p.vy); }
  const peakAt = levels.indexOf(Math.max(...levels)) / hz;
  assert.ok(Math.abs(peakAt - FLUTTER.attack) < 0.03, `peaks at ${peakAt} s`);
  assert.ok(Math.max(...vys) > 0.5, 'a little climb');
  const risesTo = vys.indexOf(Math.max(...vys)) / hz;
  assert.ok(risesTo < FLUTTER.attack + FLUTTER.decay, 'early');
  assert.equal(levels.at(-1), 0, 'decayed away');
  assert.ok(Math.abs(vys.at(-1) + 1) < 1e-6, 'and the glide holds the fall');
  // Let go mid-push: it fades over the release.
  let q = body({ y: 60, onGround: false, vy: -0.5, wings: WINGS.hp });
  for (let n = 0; n < hz * 0.2; n++) q = walk(q, { buttons: 1, jumpPressed: n === 0 });
  const held = flutterLevel(q, hz);
  q = walk(q);
  assert.ok(flutterLevel(q, hz) > 0 && flutterLevel(q, hz) < held);
  for (let n = 0; n < hz * FLUTTER.release; n++) q = walk(q);
  assert.equal(flutterLevel(q, hz), 0);
  // Pressed again (no flaps left, so only the flutter): each push less than the one before.
  const climb = (r) => { let top = -Infinity; for (let n = 0; n < hz * 0.6; n++) { r = walk(r, { buttons: 1, jumpPressed: n === 0 }); top = Math.max(top, r.vy); } for (let n = 0; n < 3; n++) r = walk(r); return [top, r]; };
  let r = body({ y: 60, onGround: false, vy: -1, wings: WINGS.hp, flaps: WINGS.lifts.length }), tops = [];
  for (let k = 0; k < 3; k++) { const [top, next] = climb({ ...r, vy: -1 }); tops.push(top); r = next; }
  assert.ok(tops[1] < tops[0] && tops[2] < tops[1], tops.join(' '));
  // Torn wings push less.
  const [whole] = climb(body({ y: 60, onGround: false, vy: -1, wings: WINGS.hp, flaps: WINGS.lifts.length }));
  const [torn] = climb(body({ y: 60, onGround: false, vy: -1, wings: 1, flaps: WINGS.lifts.length }));
  assert.ok(torn < whole);
});

test('shot wings fly worse, and at none the bag is ruined, dropped or worn again', () => {
  const { m, seat, stand, bag } = geared();
  const shooter = m.join();
  m.phase = 'playing';
  const p = () => m.seats[seat].player;
  const beside = () => ({ x: p().x + 5, y: p().y - 0.5, z: p().z - 0.5 }), west = { x: -1, y: 0, z: 0 };
  // A round past the body, through the wings out behind it: spent on them, the body untouched.
  let contact = m.projectileContact(beside(), west, 10, 0, shooter);
  assert.equal(contact.wing, p());
  assert.equal(contact.body, null);
  m.roundImpact({ ...beside(), owner: shooter }, west, contact);
  assert.equal(p().wings, 2);
  assert.ok(p().alive && p().health === 100);
  assert.ok(flapLift(p(), 0) < WINGS.lifts[0]);
  // Straight in from behind it meets the wings, then the body: it ends the body and tears them too.
  const behind = { x: p().x, y: p().y - 0.5, z: p().z - 5 };
  contact = m.projectileContact(behind, { x: 0, y: 0, z: 1 }, 10, 0, shooter);
  assert.equal(contact.body, p());
  assert.equal(contact.tore, p());
  for (const k of [1, 0]) {
    m.roundImpact({ ...beside(), owner: shooter }, west, m.projectileContact(beside(), west, 10, 0, shooter));
    assert.equal(p().wings, k);
  }
  assert.equal(m.projectileContact(beside(), west, 10, 0, shooter).wing, null, 'ruined wings stop nothing');
  // Ruined wings leave the normal double jump, with no extra flaps.
  const q = until(walk({ ...p(), y: CFG.eyeHeight, onGround: true }, { buttons: 1 }), (b) => b.vy < 0);
  const second = walk(q, { buttons: 1, jumpPressed: true });
  assert.equal(second.vy, CFG.jumpVelocity - CFG.gravity / HZ);
  assert.equal(second.flaps, undefined);
  assert.ok(walk(until(second, b => b.vy < 0), { buttons: 1, jumpPressed: true }).vy < 0);
  // Dropped and picked up again, still ruined.
  drop(m, seat);
  for (let k = 0; k < HZ * 1.5; k++) m.step();
  stand(bag.x);
  assert.equal(m.worn(seat), bag);
  assert.equal(p().wings, 0);
  assert.equal(m.snapshot().items.find((i) => i.id === bag.id).hp, 0);
});

test('a bag worn by a body that dies falls off it, its hits kept', () => {
  const { m, seat, bag } = geared();
  m.join();
  m.phase = 'playing';
  m.tearWings(m.seats[seat].player, -1, { x: 0, y: 1, z: 0 });
  m.damage(seat, 100, -1);
  m.step();
  assert.equal(bag.wearer, -1);
  assert.equal(bag.hp, WINGS.hp - 1);
});

test('wings fly on a skateboard: in the air a press flaps and a hold glides, and the bag stays on', () => {
  const skater = (over) => body({ y: 60, onGround: false, vy: -0.5, bike: true, monowheel: { type: 'skateboard', speed: 0 }, ...over });
  let p = skater({ wings: WINGS.hp }), bare = skater({});
  p = walk(p, { buttons: 1, jumpPressed: true }); bare = walk(bare, { buttons: 1, jumpPressed: true });
  assert.equal(p.flaps, 1);
  assert.ok(p.vy > 0 && bare.vy < 0, 'the flap lifts');
  for (let n = 0; n < HZ * 3; n++) { p = walk(p, { buttons: 1 }); if (n < HZ) bare = walk(bare, { buttons: 1 }); }
  assert.equal(p.wings, WINGS.hp);
  assert.ok(p.monowheel && p.bike, 'still on the board');
  assert.ok(p.glide && p.vy >= -1 - 1e-9, `held to the glide: ${p.vy}`);
  assert.ok(bare.vy < -10, 'no bag, no glide');
});
