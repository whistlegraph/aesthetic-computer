import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { HZ, CFG, move, spawn } from '../world.mjs';
import { rackFor, wingsFor } from '../armory.mjs';
import { STAGE } from '../world.mjs';
import { WINGS, flapLift } from '../wings.mjs';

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

test('flaps lift less each time, four to a time in the air, given back on landing', () => {
  let p = walk(body({ wings: WINGS.hp }), { buttons: 1 });
  const lifts = [];
  for (let k = 0; k < 5; k++) {
    p = until(p, (q) => q.vy < 0);
    p = walk(p, { buttons: 1, jumpPressed: true });
    lifts.push(p.vy);
  }
  assert.ok(lifts[0] > 6 && lifts[0] < WINGS.flap + 0.01, 'a float, not a rocket: under a jump');
  for (let k = 1; k < 4; k++) assert.ok(lifts[k] < lifts[k - 1] && lifts[k] > 0, 'each a bit weaker');
  assert.ok(lifts[4] < 0, 'the fifth does nothing');
  assert.equal(p.flaps, WINGS.flaps);
  // Higher than a jump alone.
  const peak = (q) => { let top = q.y; for (let n = 0; n < HZ * 4 && !q.onGround; n++) { q = walk(q); top = Math.max(top, q.y); } return top; };
  let high = walk(body({ wings: WINGS.hp }), { buttons: 1 }), top = 0;
  for (let k = 0; k < 4; k++) { high = until(high, (q) => q.vy < 0); top = Math.max(top, high.y); high = walk(high, { buttons: 1, jumpPressed: true }); }
  assert.ok(peak(high) > peak(walk(body(), { buttons: 1 })) + 1, 'four flaps float well over a jump');
  p = until(p, (q) => q.onGround);
  assert.equal(p.flaps, undefined);
  p = until(walk(p, { buttons: 1 }), (q) => q.vy < 0);
  assert.ok(walk(p, { buttons: 1, jumpPressed: true }).vy > 6, 'flaps again after landing');
  // Without the bag a press in the air is the landing buffer it always was.
  const bare = until(walk(body(), { buttons: 1 }), (q) => q.vy < 0);
  const pressed = walk(bare, { buttons: 1, jumpPressed: true });
  assert.ok(pressed.vy < 0 && pressed.footBuffer > 0 && pressed.flaps === undefined);
});

test('jump held while falling glides: the fall is held to a walk, and a torn wing falls faster', () => {
  const fall = (wings, buttons) => {
    let p = body({ y: 40, onGround: false, vy: 0, ...(wings === undefined ? {} : { wings }) }), most = 0;
    for (let n = 0; n < HZ * 2; n++) { p = walk(p, { buttons, fwd: 1 }); most = Math.max(most, -p.vy); }
    return { most, p };
  };
  const glide = fall(WINGS.hp, 1);
  assert.ok(glide.most <= 2.4 + 1e-9 && glide.most > 2, `held near 2.4 m/s (${glide.most})`);
  assert.ok(glide.p.glide);
  assert.ok(Math.hypot(glide.p.vx, glide.p.vz) > 4, 'and carried on across');
  assert.ok(fall(WINGS.hp, 0).most > 20, 'let go, it falls');
  assert.ok(fall(undefined, 1).most > 20, 'no bag, no glide');
  const torn = fall(1, 1).most;
  assert.ok(torn > glide.most && torn <= 6 + 1e-9);
  assert.ok(fall(0, 1).most > 20, 'ruined: no glide');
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
  assert.ok(flapLift(p(), 0) < WINGS.flap);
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
  // Worn ruined: no flap.
  let q = until(walk({ ...p(), y: CFG.eyeHeight, onGround: true }, { buttons: 1 }), (b) => b.vy < 0);
  assert.ok(walk(q, { buttons: 1, jumpPressed: true }).vy < 0);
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
