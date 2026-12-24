import test from 'node:test';
import assert from 'node:assert/strict';
import { SnowBed, BED, freshAt } from '../snowbed.mjs';
import { snowGround } from '../holiday.mjs';
import { voyage, openWater, waterSurface, shipBoxes } from '../bowl-ship.mjs';
import { walkBoxes } from '../bowl-walk.mjs';
import { HZ, eyeHeightOf, move, slabOf, spawn, STAGE_HALF } from '../world.mjs';

const laid = () => { const b = new SnowBed(); while (!b.lay(200)); return b; };
test('Snow lies on the court and the walkway, and not on the bare bank', () => {
  assert.ok(freshAt(3, 2) > .08 && freshAt(0, 15.4) > .03);
  assert.ok(freshAt(0, 13) < 0 && freshAt(0, 20) < 0);
  assert.notEqual(snowGround(3, 2), null);
});
test('A sole leaves a hollow with a rim, and falling snow fills it', () => {
  const b = laid(), was = b.depth(3, 2);
  b.dirty.clear(); b.print(3, 2, 0);
  assert.ok(b.depth(3, 2) < was * .45, 'pressed');
  assert.ok(b.dirty.size >= 1 && b.dirty.size <= 4);
  let rim = 0; for (let k = 0; k < 24; k++) { const a = k * Math.PI / 12; rim = Math.max(rim, b.depth(3 + .11 * Math.sin(a), 2 + .2 * Math.cos(a)) - freshAt(3 + .11 * Math.sin(a), 2 + .2 * Math.cos(a))); }
  assert.ok(rim > .004, 'a rim');
  for (let t = performance.now(), k = 0; k < 400; k++) b.step(t += 3000);
  assert.ok(Math.abs(b.depth(3, 2) - was) < .01, 'filled');
  assert.equal(b.worn.size, 0);
});
test('It never goes deeper than the lid it is drawn under, nor marks bare stone', () => {
  const b = laid();
  for (let k = 0; k < 60; k++) { b.heap(2, 2, .2, .05); b.dig(2.2, 2, .2); b.step(k * 16); }
  assert.ok(b.deep.every(d => d <= BED.top - .03));
  const i = b.deep.slice(); b.dig(0, 13, .1); b.print(40, 0, 0);
  assert.deepEqual(b.deep, i);
});
test('The rail loses its cap where it is hit', () => {
  const b = laid(), k = b.cap[0]; b.knock(0, 16.15);
  assert.ok(b.cap[0] < k * .2 && b.cap[200] > .03);
});
test('The holiday sea is ice: it stands still and holds the raft level', () => {
  const t = Date.UTC(2026, 11, 25) / 1000, a = voyage(t, 'holiday'), b = voyage(t + 37, 'holiday');
  assert.ok(a.iced && !voyage(t, true).iced && !voyage(t).iced);
  assert.deepEqual(a.waves, b.waves); assert.ok(a.up[1] === 1 && !a.up[0] && !a.up[2]); assert.equal(a.heave, b.heave);
  assert.equal(openWater(a, 30, 8), openWater(b, 30, 8));
});
test('A body that goes over the rail stands on the ice, walks on it and leaps from it', () => {
  const sea = voyage(Date.UTC(2026, 11, 25) / 1000, 'holiday');
  const slab = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes, ...walkBoxes()];
  let p = { ...spawn(0), x: 0, y: 4, z: -26, vx: 0, vy: 0, vz: 0, yaw: 180, pitch: 0, alive: true, onGround: false, seat: 0 };
  const go = (n, c = {}) => { for (let k = 0; k < n; k++) p = move(p, { fwd: 0, right: 0, yaw: 180, pitch: 0, buttons: 0, ...c }, [], 1 + k / HZ, slab, false, true, STAGE_HALF, null, null, sea); };
  const off = () => p.y - eyeHeightOf(p) - waterSurface(sea, p.x, p.z, p.y);
  go(HZ * 2); assert.ok(p.onGround && !p.swimming && Math.abs(off()) < .02, 'stands ' + JSON.stringify([p.y, off(), p.onGround, p.swimming]));
  const z = p.z; go(HZ, { fwd: 1 }); assert.ok(Math.abs(p.z - z) > 1.5 && p.onGround && Math.abs(off()) < .05, 'walks');
  go(HZ * 2); assert.ok(Math.hypot(p.vx, p.vz) < .3, 'and comes to a stand');
  p = { ...p, x: 0, z: -40, y: 4 }; go(HZ * 2);
  go(8, { buttons: 1 }); assert.ok(off() > 1 && p.leapt, 'leaps');
  go(HZ * 3, { buttons: 1 }); assert.ok(p.onGround && !p.swimming && !p.leapt && !p.seaTicks, 'lands, and a held button does not leap again');
});
test('From the ice beside the raft a leap clears the rail, on every side', () => {
  const sea = voyage(Date.UTC(2026, 11, 25) / 1000, 'holiday'), slab = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes, ...walkBoxes()];
  for (let yaw = 0; yaw < 360; yaw += 45) {
    const a = yaw * Math.PI / 180, r = () => Math.hypot(p.x, p.z);
    let p = { ...spawn(0), x: 32 * Math.sin(a), y: 4, z: 32 * Math.cos(a), vx: 0, vy: 0, vz: 0, alive: true, onGround: false }, up = 0;
    for (let k = 0; k < 400 && !(up > 12 && p.onGround); k++) {
      if (up || r() < 18) up++;
      p = move(p, { fwd: k > 90 ? 1 : 0, right: 0, yaw: yaw + 180, pitch: 0, buttons: up && up < 6 ? 1 : 0 }, [], 1, slab, false, true, STAGE_HALF, null, null, sea);
    }
    assert.ok(p.onGround && r() < 14 && p.y > 1.6, yaw + ' ' + r());
  }
});
