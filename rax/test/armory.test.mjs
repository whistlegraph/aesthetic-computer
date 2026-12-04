import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { ObjectStore } from '../object-store.mjs';
import { Match } from '../match.mjs';
import { HZ } from '../world.mjs';
import { rackFor, RACK_RETURN_SECONDS } from '../armory.mjs';

test('house racks supply all three pickups in the lobby and east range', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-armory-'));
  try {
    const s = new ObjectStore(dir);
    await s.load();
    const guns = s.objects('lobby').filter((o) => o.house && o.item);
    for (const rack of [guns, rackFor('east').filter(o => o.item)]) {
      assert.equal(rack.length, 3);
      assert.deepEqual(rack.map(g => [g.geometry.name, !!g.auto, !!g.scatter]),
        [['Pistol', false, false], ['SMG', true, false], ['Shotgun', false, true]]);
    }
    assert.equal(s.stored('lobby').length, 0, 'not counted as built things');
    assert.equal(s.objects('e1n1').filter((o) => o.house).length, 0);
  } finally {
    await rm(dir, { recursive: true, force: true });
  }
});

test('a house gun picked up, carried off and dropped goes back to its slot', () => {
  const m = new Match();
  m.join(); m.join(); m.phase = 'playing';
  const [gun] = rackFor('lobby');
  m.setObjects(rackFor('lobby'));
  Object.assign(m.seats[0].player, { x: gun.x, z: gun.z, yaw: 0, pitch: 0 });
  Object.assign(m.seats[1].player, { x: -8, z: 8 });
  for (let k = 0; k < HZ / 4; k++) m.step();
  const held = m.held(0);
  assert.ok(held?.house, 'picked up');
  // Walk off and drop it.
  Object.assign(m.seats[0].player, { x: gun.x - 5, z: gun.z + 5 });
  m.step();
  m.input(0, [{ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, drop: true }]);
  m.step();
  assert.equal(held.holder, -1);
  for (let k = 0; k < HZ * 2; k++) m.step();
  assert.ok(Math.hypot(held.x - held.home.x, held.z - held.home.z) > 1, 'lying where it was dropped');
  // Walk well away so it is not picked up again, then wait it out.
  Object.assign(m.seats[0].player, { x: -8, z: -8 });
  for (let k = 0; k < (RACK_RETURN_SECONDS + 1) * HZ; k++) m.step();
  assert.ok(Math.hypot(held.x - held.home.x, held.z - held.home.z) < 0.05, 'back in its slot');
});

// 🎒 Carried over a seam: listed where it is now, not at home; home again when uncarried.
test('a house gun carried over a seam is listed in the new room and not on the rack, until it goes home', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-armory-'));
  try {
    const s = new ObjectStore(dir);
    await s.load();
    const moved = s.carry('house-gun-1', 'e1n0', { x: -7.5, z: 0 });
    assert.deepEqual(moved, { origin: 'lobby', room: 'e1n0', from: 'lobby' });
    assert.ok(!s.objects('lobby').some((o) => o.id === 'house-gun-1'), 'off the rack');
    const there = s.objects('e1n0').find((o) => o.id === 'house-gun-1');
    assert.ok(there?.carried && there.item === 'shoot' && there.x === -7.5);
    // On again, one more room over: still from the lobby.
    assert.equal(s.carry('house-gun-1', 'e2n0', { x: -7.5, z: 1 }).from, 'e1n0');
    assert.ok(!s.objects('e1n0').some((o) => o.id === 'house-gun-1'));
    assert.equal(s.uncarry('house-gun-1').origin, 'lobby');
    assert.ok(s.objects('lobby').some((o) => o.id === 'house-gun-1' && !o.carried), 'back on the rack');
    assert.ok(!s.objects('e2n0').some((o) => o.id === 'house-gun-1'));
    // Carried back into its own room: simply home.
    s.carry('house-gun-2', 'e1n0', { x: 0, z: 0 });
    s.carry('house-gun-2', 'lobby', { x: 0, z: 0 });
    assert.equal(s.carried.size, 0);
  } finally {
    await rm(dir, { recursive: true, force: true });
  }
});

test('a carried-in thing left lying asks to go home', () => {
  const m = new Match();
  m.join(); m.join(); m.phase = 'playing';
  const [gun] = rackFor('lobby');
  m.setObjects([{ ...gun, x: 0, z: 0, house: false, carried: true }]);
  Object.assign(m.seats[0].player, { x: -8, z: -8 });
  Object.assign(m.seats[1].player, { x: 8, z: 8 });
  for (let k = 0; k < (RACK_RETURN_SECONDS + 1) * HZ; k++) m.step();
  assert.deepEqual(m.goingHome, [gun.id]);
});

// 🧟 The east room: two scarecrows and two zombies, all targets that take hits.
test('the east room stands scarecrows and zombies as targets', () => {
  const list = rackFor('east').filter((o) => o.target);
  assert.deepEqual(list.map((o) => o.geometry.name).sort(), ['Scarecrow', 'Scarecrow', 'Zombie', 'Zombie']);
  const m = new Match();
  m.setObjects(rackFor('east'));
  assert.equal(m.targets.length, 4);
});

// 🧟 The lobby's range: scarecrows and zombies in the plaza, clear of the dispenser and planters.
test('the lobby stands two scarecrows and two zombies along the east wall', () => {
  const list = rackFor('lobby').filter((o) => o.target);
  assert.deepEqual(list.map((o) => o.geometry.name).sort(), ['Scarecrow', 'Scarecrow', 'Zombie', 'Zombie']);
  assert.ok(list.every((o) => o.x > 6 && o.z < -1 && Math.hypot(o.x - 3, o.z + 5) > 2), 'on the east side, clear of the dispenser');
  const m = new Match();
  m.setObjects(rackFor('lobby'));
  assert.equal(m.targets.length, 4);
});

test('Origin pistol hand contacts travel with the animated handle', async () => {
  const { sourceFrame } = await import('../object-language.mjs');
  const { gripPoint } = await import('../sights.mjs');
  const { STAGE } = await import('../world.mjs');
  const [pistol] = rackFor(STAGE);
  const { part, thumb, fingers, palm, wrist } = pistol.grip;
  const handle = time => sourceFrame(pistol.geometry, time).boxes[part];
  const rest = handle(0), moving = handle(0.4);
  assert.ok(Math.abs(moving.z - rest.z) > 0.005);
  assert.ok(palm[0] < -rest.w / 2 && thumb[0] > rest.w / 2);
  assert.ok(fingers.slice(1).every(([x,,z]) => x > 0 && z >= rest.d / 2));
  for (const p of [wrist, palm, thumb, ...fingers]) {
    const place = box => gripPoint({ x: 2, y: 1, z: 3, yaw: Math.PI / 2, pitch: 0 },
      [box.x + p[0], box.y + p[1], box.z + p[2]]);
    const a = place(rest), b = place(moving);
    assert.ok(Math.abs(b[0] - a[0] - (moving.z - rest.z)) < 1e-7);
    assert.ok(Math.hypot(a[1] - b[1], a[2] - b[2]) < 1e-7);
  }
});

// 🎯 Brought up, each house gun is held by its own sights and never covers
// the middle of the view: whichever way the eye looks and at every moment of
// the gun's kick, nothing of it that is in front of the eye comes within
// 0.6° of the line of sight, and the ears of its rear notch stand over it.
test('aimed down its sights, no house gun cuts into the middle of the view', async () => {
  const { sourceFrame } = await import('../object-language.mjs');
  const { aimedGrip } = await import('../sights.mjs');
  const { direction, STAGE } = await import('../world.mjs');
  const { NEAR } = await import('../planet.mjs');
  const CLEAR = Math.tan((0.6 * Math.PI) / 180);
  const near = (ax, ay, bx, by) => { // how near the segment a-b comes to the middle
    const dx = bx - ax, dy = by - ay, t = Math.max(0, Math.min(1, -(ax * dx + ay * dy) / (dx * dx + dy * dy || 1)));
    return Math.hypot(ax + dx * t, ay + dy * t);
  };
  const guns = rackFor(STAGE);
  assert.deepEqual(guns.map((g) => g.geometry.name).sort(), ['Pistol', 'Railgun', 'SMG', 'Shotgun']);
  for (const gun of guns) {
    assert.ok(gun.version >= 2);
    let ears = 0;
    for (const [yaw, pitch] of [[0, 0], [37, 20], [200, -60], [-90, 84]]) for (let time = 0; time < 3.3; time += 0.07) {
      const v = sourceFrame(gun.geometry, time).vertices;
      const f = direction(yaw, pitch), up = direction(yaw, pitch + 90), r = direction(yaw + 90);
      const eye = { x: 3, y: 1.6, z: -4 };
      const g = aimedGrip(v, eye, [f.x, f.y, f.z], [up.x, up.y, up.z]);
      const cy = Math.cos(g.yaw), sy = Math.sin(g.yaw), cp = Math.cos(g.pitch), sp = Math.sin(g.pitch);
      for (let i = 0; i < v.length; i += 18) {
        let p = [0, 1, 2].map((j) => { // (as project.mjs draw turns and places a corner: across, up, ahead)
          const lx = v[i + j * 6], ly = v[i + j * 6 + 1], lz = v[i + j * 6 + 2];
          const py = ly * cp - lz * sp, pz = ly * sp + lz * cp;
          const w = [lx * cy + pz * sy + g.x - eye.x, py + g.y - eye.y, -lx * sy + pz * cy + g.z - eye.z];
          const d = (a) => w[0] * a.x + w[1] * a.y + w[2] * a.z;
          return [d(r), d(up), d(f)];
        });
        // (What is behind the near plane is not drawn: the triangle is cut there.)
        const cut = [];
        p.forEach((a, k) => {
          const b = p[(k + 1) % 3];
          if (a[2] >= NEAR) cut.push(a);
          if (a[2] >= NEAR !== b[2] >= NEAR) { const t = (NEAR - a[2]) / (b[2] - a[2]); cut.push(a.map((c, n) => c + (b[n] - c) * t)); }
        });
        if (cut.length < 3) continue;
        const s = cut.map(([x, y, z]) => [x / z, y / z]);
        if (s.some(([, y]) => y > 0)) ears++;
        const turns = s.map((a, k) => { const b = s[(k + 1) % s.length]; return a[0] * b[1] - a[1] * b[0]; });
        assert.ok(!(turns.every((x) => x > 0) || turns.every((x) => x < 0)), `${gun.geometry.name}: not over the middle`);
        s.forEach((a, k) => assert.ok(near(...a, ...s[(k + 1) % s.length]) > CLEAR, `${gun.geometry.name}: clear of the middle`));
      }
    }
    assert.ok(ears > 0, `${gun.geometry.name}: the ears of its notch stand over the line of sight`);
  }
});
