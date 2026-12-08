import test from 'node:test';
import assert from 'node:assert/strict';
import { Match, CLIP } from '../match.mjs';
import { HZ, WORLD, STAGE_HALF, along, direction, slabOf, muzzleOf, muzzleAt, surfaceHit, spawn } from '../world.mjs';
import { cube, shotContact, shotDirection, shotPixel } from '../hitboxes.mjs';
import { Rounds, ROUND_SPEED } from '../rounds.mjs';
import { Projector } from '../project.mjs';
import { BalloonDispenser } from '../balloons.mjs';
import { houseSmg, rackFor } from '../armory.mjs';
import { MovementInput } from '../movement-input.mjs';

// One body alone in a room (waiting), holding a gun: house or its own.
const armed = (house = true) => {
  const m = new Match(), seat = m.join();
  m.nearOpponent = true;
  const [gun] = rackFor('lobby');
  const thing = house ? gun : { ...gun, id: 'made-gun', house: false };
  m.setObjects([thing]);
  Object.assign(m.seats[seat].player, { x: thing.x, z: thing.z, yaw: 0, pitch: 0 });
  for (let k = 0; k < HZ / 4; k++) m.step();
  assert.ok(m.held(seat), 'picked up');
  return { m, seat, it: m.held(seat) };
};
const press = (m, seat, extra = {}) => { m.input(seat, [{ seq: m.seats[seat].ack + 1, fwd: 0, right: 0, yaw: 0, pitch: 0, use: true, ...extra }]); m.step(); };

test('a round leaves the barrel\'s end: forward of the hand by the gun\'s own length, along the aim', () => {
  const { m, seat, it } = armed();
  const muzzle = muzzleOf(rackFor('lobby')[0].geometry);
  assert.ok(muzzle && muzzle.z > 0.05, 'the pistol has a barrel that reaches forward');
  assert.deepEqual(it.muzzle, muzzle);
  const p = { ...spawn(0), x: 0, z: 0, yaw: 0, pitch: 0 }, hand = muzzleAt(p), end = muzzleAt(p, muzzle);
  assert.ok(Math.abs(end.z - hand.z - muzzle.z) < 1e-9 && Math.abs(end.y - hand.y - muzzle.y) < 1e-9 && Math.abs(end.x - hand.x) < 1e-9);
  // Aimed straight up, forward is up.
  const up = muzzleAt({ ...p, pitch: 85 }, muzzle), upHand = muzzleAt({ ...p, pitch: 85 });
  assert.ok(up.y - upHand.y > muzzle.z * 0.9);
  press(m, seat);
  const shot = m.events.find((e) => e.type === 'shot');
  const q = m.seats[seat].player, want = muzzleAt(q, muzzle);
  assert.ok(Math.hypot(shot.at.x - want.x, shot.at.y - want.y, shot.at.z - want.z) < 0.5, 'fired from there');
});

test('a round goes where the crosshair is: aimed at the middle of a head it meets the head, from near and from far', () => {
  for (const far of [3, 9, 20]) {
    const { m, seat } = armed();
    m.waves = true;
    m.setWalls([slabOf(WORLD)]); // (a roof: no wall between the gun and a head out in the open)
    const p = m.seats[seat].player;
    Object.assign(p, { x: 0, z: 0, yaw: 0, pitch: 0 });
    // A head dead ahead at the eye's own height, standing still.
    const head = { id: 'head-t', head: true, x: 0, y: p.y, z: far, vx: 0, vy: 0, vz: 0, yaw: 0 };
    m.heads = [head]; m.wave = 1; m.headsOwed = 0;
    m.stepHeads = () => { m.heads = m.heads.filter((h) => m.zombies.includes(h)); }; // (it does not come on: only the shot is tried)
    press(m, seat);
    for (let k = 0; k < 90 && m.heads.length; k++) m.step();
    assert.equal(m.heads.length, 0, `met at ${far} m`);
  }
});

test('a gun holds a clip: the last round leaves it held, the next press throws it, it breaks on impact, and a made gun is taken out of the room', () => {
  for (const house of [true, false]) {
    const { m, seat, it } = armed(house);
    assert.equal(it.ammo, CLIP);
    Object.assign(m.seats[seat].player, { x: 0, z: 0 });
    // (Fired at the sky: a round come back off a wall would end the body, and a body that falls drops its gun.)
    for (let k = 0; k < CLIP * HZ && it.ammo > 0; k++) press(m, seat, { pitch: 80 });
    assert.ok(m.seats[seat].player.alive);
    assert.equal(it.ammo, 0);
    assert.equal(it.holder, seat);
    assert.ok(!m.events.some(e => e.type === 'throw'));
    for (let k = 0; k < HZ; k++) press(m, seat, { pitch: 80, repeatUse: true });
    assert.equal(it.holder, seat, 'held fire cannot throw');
    press(m, seat, { pitch: 80 });
    assert.equal(it.holder, -1, 'next press throws');
    assert.ok(it.spent || it.awayUntil, 'empty');
    assert.ok(m.events.some(e => e.type === 'shot') && m.events.some(e => e.type === 'throw' && e.item === it.id));
    if (it.spent) assert.ok(Math.hypot(it.vx, it.vy, it.vz) > 12, 'thrown clear of the hand');
    Object.assign(m.seats[seat].player, { x: -7, z: -7 }); // (stand clear: nothing empty is picked up anyway)
    for (let k = 0; k < HZ * 2; k++) m.step();
    assert.ok(it.awayUntil > 0 && !it.spent, 'broke where it fell');
    if (house) {
      assert.deepEqual(m.broken, []);
      for (let k = 0; k < HZ * 4; k++) m.step();
      assert.equal(it.ammo, CLIP);
      assert.ok(it.y === 0 && Math.hypot(it.x - it.home.x, it.z - it.home.z) < 0.05, 'back on the rack, loaded');
    } else assert.deepEqual(m.broken, ['made-gun'], 'the server is told to take it out');
  }
});

test('alone in a room, a body\'s own round come back off a wall ends it: it gibs and is stood up again', () => {
  const m = new Match(), seat = m.join();
  assert.equal(m.phase, 'waiting');
  const p = m.seats[seat].player;
  Object.assign(p, { x: 0, z: 0 });
  // A round of its own, past its safe moment, flying at it.
  m.bullets.push({ x: p.x, y: p.y - 0.6, z: p.z - 2, vx: 0, vy: 0, vz: 32, owner: seat, born: m.tick, safeUntil: m.tick, bounces: 1, id: 999 });
  const life = p.life;
  for (let k = 0; k < 10 && m.seats[seat].player.alive; k++) m.step();
  assert.equal(m.seats[seat].player.alive, false);
  assert.ok(m.events.some((e) => e.type === 'gib' && e.seat === seat));
  for (let k = 0; k < HZ + 5; k++) m.step();
  assert.ok(m.seats[seat].player.alive && m.seats[seat].player.life === life + 1, 'stood up again');
});

test('off a platform a round meets no wall and no floor: only the block', () => {
  const slab = slabOf(WORLD), out = { x: 1, y: 0, z: 0 }, down = { x: 0, y: -1, z: 0 };
  assert.ok(surfaceHit({ x: 0, y: 1, z: 0 }, out, 100), 'a walled room stops it');
  assert.equal(surfaceHit({ x: 0, y: 1, z: 0 }, out, 100, [], 0, WORLD, null, slab), null);
  assert.equal(surfaceHit({ x: WORLD + 3, y: 5, z: 0 }, down, 100, [], 0, WORLD, null, slab), null, 'no floor beside the block');
  const top = surfaceHit({ x: 0, y: 5, z: 0 }, down, 100, [], 0, WORLD, null, slab);
  assert.ok(top && Math.abs(top.t - 5) < 1e-9 && top.normal.y === 1, 'the block\'s top is floor');
  const side = surfaceHit({ x: WORLD + 3, y: -0.2, z: 0 }, { x: -1, y: 0, z: 0 }, 100, [], 0, WORLD, null, slab);
  assert.ok(side && side.normal.x === 1, 'and its side is a wall');
});

test('an SMG fires for as long as its trigger is held, each round a step further along its arpeggio, and a breath starts it over', () => {
  const m = new Match(), seat = m.join();
  m.nearOpponent = true;
  const smg = { ...rackFor('lobby')[0], auto: true };
  m.setObjects([smg]);
  Object.assign(m.seats[seat].player, { x: smg.x, z: smg.z, yaw: 0, pitch: 0 });
  for (let k = 0; k < HZ / 4; k++) m.step();
  const it = m.held(seat);
  assert.ok(it?.auto, 'picked up, and known for what it is');
  assert.ok(it.ammo > CLIP, 'a longer magazine than the pistol');
  assert.equal(m.snapshot().items.find((i) => i.id === smg.id).auto, 1, 'the page is told');
  // (Its own count of inputs: a match takes them from 1.)
  let n = 0;
  const shots = () => m.events.filter((e) => e.type === 'shot');
  // (Short, and aimed up: alone in a room a body's own rounds come back off the walls.)
  const hold = () => { m.input(seat, [{ seq: ++n, fwd: 0, right: 0, yaw: 0, pitch: 60, use: true }]); m.step(); };
  for (let k = 0; k < 17; k++) hold();
  assert.deepEqual(shots().map((e) => e.arp), [0, 1, 2, 3], 'four rounds where the pistol has one, counted from the pull');
  for (let k = 0; k < Math.round(HZ * 0.45); k++) m.step();
  assert.ok(m.held(seat), 'still in hand');
  hold();
  assert.equal(shots().at(-1).arp, 0, 'let go and pulled again, the run starts over');
});

test('two strafing SMGs fire on the same ticks when both lanes carry the trigger', () => {
  const match = new Match();
  match.nearOpponent = true;
  const seats = [match.join(), match.join()];
  match.phase = 'playing';
  const guns = seats.map(seat => houseSmg({ id: 'smg-' + seat, x: seat ? -2 : 2, z: seat ? 4 : -4 }));
  match.setObjects(guns);
  for (const seat of seats) Object.assign(match.seats[seat].player, { x: guns[seat].x, z: guns[seat].z });
  for (let i = 0; i < 16; i++) match.step();
  const initialAmmo = seats.map(seat => match.held(seat).ammo);
  const lanes = seats.map(() => new MovementInput());
  const shots = seats.map(() => []);
  for (let seq = 1; seq <= 36; seq++) {
    for (const seat of seq % 2 ? seats : [...seats].reverse()) {
      const command = { seq, right: 0.8, fwd: 0, yaw: seat ? 180 : 0, pitch: 12,
        use: true, repeatUse: seq > 1, buttons: 0 };
      const udpFirst = (seat + seq) % 2 === 0;
      lanes[seat].receive(match, seat, 1, [command], udpFirst);
      lanes[seat].receive(match, seat, 1, [command], !udpFirst);
    }
    match.step();
    for (const event of match.events) {
      if (event.tick === match.tick && event.type === 'shot') shots[event.seat].push(match.tick);
    }
  }
  assert.ok(match.seats[0].player.x < match.seats[1].player.x, 'players crossed while firing');
  assert.ok(shots[0].length >= 6, 'both bursts lasted several firing intervals');
  assert.deepEqual(shots[0], shots[1], 'neither seat loses a same-tick shot');
  for (const seat of seats) assert.equal(initialAmmo[seat] - match.held(seat).ammo, shots[seat].length);
});

test('wave safety consumes no round until an enemy materializes and returns on the last kill', () => {
  const { m, seat, it } = armed();
  m.waves = true;
  const shooter = m.seats[seat], ammo = it.ammo, ready = it.ready;
  m.headsOwed = 3;
  m.useItem(shooter, { use: true });
  assert.equal(m.snapshot().gunSafe, true);
  assert.deepEqual([it.ammo, it.ready, m.bullets.length], [ammo, ready, 0]);
  assert.equal(m.events.filter(e => e.type === 'safety').length, 1);
  m.heads.push(m.skyArrival());
  assert.equal(m.snapshot().gunSafe, false);
  m.useItem(shooter, { use: true });
  assert.equal(it.ammo, ammo - 1);
  m.heads = [];
  assert.equal(m.snapshot().gunSafe, true);
  m.waves = false; m.nearOpponent = false;
  assert.equal(m.gunSafe, true);
});

test('pistol handoffs start at the displayed pose, including a reversed pickup', async () => {
  const { carryPose } = await import('../sights.mjs');
  const ground = { x: 0, y: 0, z: 0, yaw: 3.1, pitch: 0 };
  const hand = { x: 1, y: 1.4, z: 0.45, yaw: -3.1, pitch: -0.2 };
  const loose = carryPose(null, ground, -1, 0);
  const pickup = carryPose(loose, hand, 0, 10);
  assert.deepEqual(pickup.pose, ground);
  const half = carryPose(pickup, hand, 0, 125);
  assert.equal(half.pose.y, 0.7);
  assert.ok(Math.abs(half.pose.yaw - Math.PI) < 1e-6);
  const released = carryPose(half, ground, -1, 126);
  assert.deepEqual(released.pose, half.pose);
  assert.equal(released.reach, half.reach);
  const done = carryPose(released, ground, -1, 400);
  assert.deepEqual(done.pose, ground);
  assert.equal(done.reach, 0);
});

test('an empty gun bursts at its first wall and a saved empty throw stays spent', () => {
  const { m, seat, it } = armed(false);
  const p = m.seats[seat].player;
  Object.assign(p, { x: 0, z: 0, pitch: 0, yaw: 0 });
  m.setObjects([...m.tapeObjects, { id: 'barrier', x: 0, z: 2,
    geometry: { boxes: [{ x: 0, y: 1, z: 0, w: 2, h: 2, d: .12 }] } }]);
  it.ammo = 1;
  m.useItem(m.seats[seat], { use: true });
  assert.equal(m.bullets.length, 1);
  assert.equal(m.held(seat), it);
  m.useItem(m.seats[seat], { use: true });
  assert.equal(m.bullets.length, 1);
  assert.equal(m.held(seat), null);
  const saved = m.flight(), fresh = armed(false);
  fresh.m.resume(saved);
  assert.equal(fresh.it.spent, true);
  assert.equal(fresh.it.ammo, 0);
  for (let n = 0; n < HZ; n++) { m.tick++; m.stepItems(); }
  const hits = m.events.filter(e => e.type === 'blast' && e.item === it.id);
  assert.equal(hits.length, 1);
  assert.ok(hits[0].at.y > .5 && Math.abs(hits[0].at.z - 1.94) < .02);
  assert.equal(hits[0].seat, seat);
  assert.deepEqual(m.broken, [it.id]);
});

test('the rack displays four independent choices, reserves an aimed reach and requires a fresh use to fire', () => {
  const m = new Match(), seat = m.join(), other = m.join();
  m.half = STAGE_HALF;
  m.setWalls([slabOf(STAGE_HALF)]);
  m.balloons = new BalloonDispenser();
  const guns = rackFor('origin');
  const smg = guns.find(it => it.auto);
  m.setObjects(guns);
  for (const s of m.seats.filter(Boolean)) Object.assign(s.player, { x: smg.x, z: -10, yaw: 0, pitch: -18 });
  const items = m.snapshot().items;
  assert.equal(new Set(items.map(it => it.x)).size, 4);
  assert.ok(items.every(it => it.y > .8 && it.holder === -1));
  m.useItem(m.seats[seat], { use: true });
  m.useItem(m.seats[other], { use: true });
  for (let i = 0; i < 12; i++) m.step();
  const grasp = m.snapshot().items.find(it => it.id === smg.id);
  assert.equal(grasp.grabber, seat);
  assert.equal(grasp.holder, -1);
  assert.ok(grasp.reach > 0 && grasp.reach < 1);
  for (let i = 0; i < 15; i++) m.step();
  assert.equal(m.held(seat)?.id, smg.id);
  assert.equal(m.events.filter(e => e.type === 'pickup' && e.item === smg.id).length, 1);
  assert.equal(m.gunSafe, false);
  m.useItem(m.seats[seat], { use: true, repeatUse: true });
  assert.equal(m.events.filter(e => e.type === 'shot').length, 0);
  m.useItem(m.seats[seat], { use: true });
  assert.equal(m.events.filter(e => e.type === 'shot').length, 1);
});

test('walking over a gun reaches quickly and losing the reach releases its reservation', () => {
  const m = new Match(), seat = m.join();
  m.half = STAGE_HALF;
  m.setWalls([slabOf(STAGE_HALF)]);
  m.balloons = new BalloonDispenser();
  m.setObjects(rackFor('origin'));
  const p = m.seats[seat].player;
  const gun = m.items.get('house-smg-stage');
  Object.assign(p, { x: gun.x, z: -10, yaw: 0, pitch: -18 });
  m.useItem(m.seats[seat], { use: true });
  p.z = -13;
  m.step();
  assert.equal(gun.grab, undefined);
  Object.assign(m.seats[seat].player, { x: gun.x, z: gun.z });
  m.step();
  for (let i = 0; i < 4; i++) m.step();
  assert.equal(m.held(seat), null);
  assert.equal(m.snapshot().items.find(it => it.id === gun.id).reach, .5);
  for (let i = 0; i < 4; i++) m.step();
  assert.equal(m.held(seat)?.id, gun.id);
});

test('chase sight and local round agree with a Match shot across the continuous zoom range', () => {
  for (const scenario of ['head', 'lock', 'covered lock', 'floor']) {
    const { m, seat, it } = armed();
    const shooter = m.seats[seat], p = shooter.player;
    Object.assign(p, { x: 0, y: 2, z: 0, yaw: 0, pitch: scenario === 'floor' ? -26 : 0 });
    const head = { id: 17, x: scenario.includes('lock') ? 1.5 : 0, y: 2, z: 8 };
    head.box = cube(head, 0.55);
    m.heads = [head];
    m.zombies = [head];
    if (scenario === 'covered lock') {
      m.objects = [{ x: 0, z: 3, geometry: { boxes: [{ x: 0, y: 1, z: 0, w: 5, h: 4, d: 0.2 }] } }];
    }
    const lock = scenario.includes('lock') ? head : null;
    m.useItem(shooter, { use: true, ...(lock && { lock: 'head:17' }) });
    const bullet = m.bullets[0];
    assert.ok(bullet);
    const authoritative = { x: bullet.vx / ROUND_SPEED, y: bullet.vy / ROUND_SPEED, z: bullet.vz / ROUND_SPEED };
    const rounds = new Rounds();
    rounds.fire(p, 1, it.muzzle, 300, [head], lock);
    for (const axis of ['x', 'y', 'z']) {
      assert.equal(rounds.mine[0][axis], bullet[axis]);
      assert.equal(rounds.mine[0]['v' + axis], bullet['v' + axis]);
    }
    const muzzle = muzzleAt(p, it.muzzle), dir = shotDirection(p, direction(p.yaw, p.pitch), muzzle, [head], lock);
    const contact = shotContact(muzzle, dir, { objects: m.objects, half: m.half, time: m.tick / HZ,
      open: m.open, slab: m.slab, actors: [{ ...head, id: 'head:17' }], players: [p], seat });
    const result = m.projectileContact(bullet, authoritative, 1000, m.tick / HZ, seat);
    const hit = along(bullet, authoritative, Math.min(result.at, result.surface?.t ?? Infinity));
    if (scenario === 'covered lock') assert.ok(hit.z < head.z - 1);
    assert.deepEqual(contact, hit);
    for (const [width, height] of [[480, 270], [269, 479]]) {
      const camera = new Projector({});
      for (let step = 0; step <= 60; step++) {
        const boom = 0.45 + (14 - 0.45) * step / 60;
        for (const shoulder of [-1, 1]) {
          camera.camera({ x: shoulder * Math.min(1.1, boom * 0.26), y: 2 + boom * 0.22, z: -boom },
            { x: 0, y: 2, z: 20 }, width / height);
          const pixel = shotPixel(camera, contact, dir, width, height), projected = camera.project(hit.x, hit.y, hit.z);
          assert.ok(Math.abs(pixel.x + (width % 2) / 2 - projected.x * width / 2) <= 0.5);
          assert.ok(Math.abs(pixel.y + (height % 2) / 2 - projected.y * height / 2) <= 0.5);
        }
      }
    }
  }
});

test('a snapped shot leads a crossing enemy from the muzzle even as the camera is still turning', () => {
  const { m, seat } = armed();
  const shooter = m.seats[seat], p = shooter.player;
  Object.assign(p, { x: 0, y: 2, z: 0, yaw: 90, pitch: 0 });
  const enemy = { id: 'crossing', head: true, x: 0, y: 2, z: 10, vx: 6, vy: 0, vz: 0, r: .32 };
  m.heads = [enemy];
  m.useItem(shooter, { use: true, lock: 'head:crossing', sight: { x: 20, y: 2, z: 0 } });
  const b = m.bullets[0], flight = (enemy.z - b.z) / b.vz;
  assert.ok(flight > 0 && flight < .65);
  assert.ok(Math.abs(b.x + b.vx * flight - (enemy.x + enemy.vx * flight)) < .001);
  assert.ok(Math.abs(b.y + b.vy * flight - enemy.y) < .001);
  const muzzle = muzzleAt(p, m.held(seat).muzzle);
  const laser = m.lockAim('head:crossing', p, direction(90, 0), muzzle, Infinity);
  const range = (enemy.z - muzzle.z) / laser.z;
  assert.ok(Math.abs(muzzle.x + laser.x * range - enemy.x) < .001);
});

test('an open shot uses the camera vanishing point and hides behind the camera', () => {
  const dir = direction(0, 0), camera = new Projector({});
  const contact = shotContact({ x: 1, y: 4, z: 0 }, dir, { objects: [], actors: [], players: [],
    half: 10, open: ['north'], time: 0, seat: 0 });
  assert.equal(contact, null);
  for (const x of [-4, 0, 3]) {
    camera.camera({ x, y: 2, z: -6 }, { x, y: 2, z: 9 }, 1);
    assert.deepEqual(shotPixel(camera, contact, dir, 240, 240), { x: 0, y: 0 });
    assert.equal(shotPixel(camera, null, { x: 0, y: 0, z: -1 }, 240, 240), null);
  }
});

test('a dragged sight steers the predicted and room rounds independently of walking direction', () => {
  const { m, seat, it } = armed();
  const p = m.seats[seat].player;
  const sight = { x: p.x + 5, y: p.y + 3, z: p.z + 4 };
  press(m, seat, { sight });
  const origin = m.events.find(e => e.type === 'shot').at;
  const bullet = m.bullets[0];
  const rounds = new Rounds();
  rounds.fire(p, 0, it.muzzle, 300, [], null, sight);
  assert.equal(p.yaw, 0);
  assert.equal(p.pitch, 0);
  const distance = Math.hypot(sight.x - origin.x, sight.y - origin.y, sight.z - origin.z);
  for (const axis of ['x', 'y', 'z']) {
    const speed = bullet['v' + axis];
    assert.ok(Math.abs(speed - ROUND_SPEED * (sight[axis] - origin[axis]) / distance) < 1e-8);
    assert.equal(rounds.mine[0]['v' + axis], speed);
  }
});

test('the fourth rack pickup pops a balloon immediately and stops its pulse there', () => {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setWalls([slabOf(STAGE_HALF)]);
  m.balloons = new BalloonDispenser();
  for (let i = 0; i < HZ; i++) m.step();
  const b = m.balloons.balls[0];
  const start = { x: b.x, y: b.y, z: b.z - 3 };
  const end = m.railShot(start, { x: 0, y: 0, z: 1 }, 0);
  assert.ok(Math.abs(end.z - (b.z - b.r)) < 1e-6);
  assert.equal(m.balloons.balls.length, 0);
  assert.ok(m.events.some(e => e.type === 'balloonpop' && e.balloon === b.id));
});

test('railgun pulses hit immediately and stop at cover, with one charge per cooldown', () => {
  const m = new Match(), seat = m.join(), s = m.seats[seat];
  const gun = rackFor('origin').find(g => g.rail);
  m.setObjects([gun]);
  const held = m.items.get(gun.id);
  held.holder = seat;
  m.nearOpponent = true;
  Object.assign(s.player, { x: 0, z: 0, yaw: 0, pitch: 0 });
  const box = { xMin: -1, xMax: 1, yMin: 0, yMax: 3, zMin: 7, zMax: 8 };
  m.targets = [{ id: 'target', box, total: 0 }];
  const fire = () => m.useItem(s, { use: true, sight: { x: 0, y: 1.4, z: 7 } });
  fire();
  const shot = () => m.events.filter(e => e.type === 'shot').at(-1);
  assert.equal(shot().seat, seat);
  assert.ok(Math.abs(shot().beam.z - 7) < 1e-6);
  assert.ok(m.targets[0].total > 0);
  assert.equal(m.snapshot().items.find(i => i.id === gun.id).rail, 1);
  assert.equal(held.ammo, 3);
  fire();
  assert.equal(held.ammo, 3);
  const damage = m.targets[0].total;
  m.setWalls([{ ...box, zMin: 3, zMax: 3.4 }]);
  m.tick = held.ready;
  fire();
  assert.ok(Math.abs(shot().beam.z - 3) < 1e-6);
  assert.equal(m.targets[0].total, damage);
  assert.equal(held.ammo, 2);
  assert.equal(m.bullets.length, 0);
});

// 🔫 (2026-12-03, @jeffrey: "the railgun isnt doing damage": a rail's pulse ends a head on the command, before the heads are stood among what a round can meet again; it stayed ended.)
test('a railgun pulse ends a flying head for good', () => {
  const m = new Match(), seat = m.join(), s = m.seats[seat];
  const gun = rackFor('origin').find(g => g.rail);
  m.setObjects([gun]);
  m.items.get(gun.id).holder = seat;
  m.nearOpponent = true;
  Object.assign(s.player, { x: 0, z: 0, yaw: 0, pitch: 0 });
  const h = { id: 77, x: 0, y: 1.4, z: 7, r: 0.45, kind: 'head', stage: 0, head: true, vx: 0, vy: 0, vz: 0,
    box: { xMin: -0.45, xMax: 0.45, yMin: 0.95, yMax: 1.85, zMin: 6.55, zMax: 7.45 } };
  m.heads = [h];
  m.zombies = [h];
  m.useItem(s, { use: true, sight: { x: 0, y: 1.4, z: 7 } });
  m.aimHeads();
  m.stepHeads();
  assert.equal(m.heads.length, 0);
  assert.ok(m.events.some(e => e.type === 'headpop'));
});

// 🔫 (2026-12-03, @jeffrey: "why doesnt $867 destroy enemies yet?": on the server this.zombies is set to the horde's walkers alone before each step, and a pulse lands on the command, before aimHeads stands the heads among them again.)
test('a railgun pulse ends a head the server has not yet stood among the zombies', () => {
  const m = new Match(), seat = m.join(), s = m.seats[seat];
  const gun = rackFor('origin').find(g => g.rail);
  m.setObjects([gun]);
  m.items.get(gun.id).holder = seat;
  m.nearOpponent = true;
  Object.assign(s.player, { x: 0, z: 0, yaw: 0, pitch: 0 });
  m.heads = [{ id: 78, x: 0, y: 1.4, z: 7, r: 0.45, kind: 'head', stage: 0, head: true, vx: 0, vy: 0, vz: 0 }];
  m.zombies = []; // (server.mjs: room.match.zombies = horde.inRoom(key))
  m.useItem(s, { use: true, sight: { x: 0, y: 1.4, z: 7 } });
  assert.ok(m.events.some(e => e.type === 'headpop'));
  m.aimHeads();
  m.stepHeads();
  assert.ok(!m.heads.some(h => h.id === 78));
});

test('an empty gun thrown at a head ends it, though the server stands the heads among the zombies only late in a step', () => {
  const m = new Match(), seat = m.join(), s = m.seats[seat];
  const gun = rackFor('origin').find(g => !g.rail);
  m.setObjects([gun]);
  const it = m.items.get(gun.id);
  Object.assign(it, { holder: seat, ammo: 0 });
  m.nearOpponent = true;
  m.waves = true;
  Object.assign(s.player, { x: 0, z: 0, yaw: 0, pitch: 0 });
  m.heads = [{ id: 79, x: 0, y: 1.3, z: 3, r: 0.45, kind: 'head', stage: 0, head: true, vx: 0, vy: 0, vz: 0, speed: 0, pace: 0 }];
  m.useItem(s, { use: true });
  assert.ok(it.spent);
  for (let k = 0; k < 30 && !m.events.some(e => e.type === 'headpop'); k++) {
    m.zombies = []; // (server.mjs: room.match.zombies = horde.inRoom(key), before every step)
    for (const h of m.heads) Object.assign(h, { x: 0, y: 1.3, z: 3 });
    m.step();
  }
  assert.ok(m.events.some(e => e.type === 'headpop'));
});

test('both a loaded toss and an empty throw hit the elevated Brass Molar once and respect cover', () => {
  for (const ammo of [0, 4]) for (const blocked of [false, true]) {
    const {m,seat,it}=armed();
    m.waves = true;
    m.tick = 120;
    const shooter = m.seats[seat];
    Object.assign(shooter.player, {x:0,y:9,z:0,yaw:0,pitch:0});
    Object.assign(it,{ammo,holder:seat});
    const boss = { id:'tooth',head:true,kind:'brass-molar',boss:true,stage:0,
      hp:8,max:8,x:0,y:10,z:8,yaw:0,born:0 };
    m.heads=[boss];
    m.aimHeads();
    if (blocked) m.setWalls([{type:'box', wavePlatform:'test',xMin:-3,xMax:3,yMin:6,yMax:15,zMin:3,zMax:3.5}]);
    m.useItem(shooter,{use:!ammo,drop:!!ammo,lock:'head:tooth'});
    assert.equal(it.holder,-1);
    for (let i=0;i<50;i++) { m.tick++; m.stepItems(); }
    assert.equal(boss.hp,blocked ? 8 : 7,JSON.stringify({ammo,blocked}));
    assert.equal(m.events.filter(e=>e.type==='bosshit').length,blocked ? 0 : 1);
    if (ammo) assert.equal(it.ammo,ammo);
  }
});
