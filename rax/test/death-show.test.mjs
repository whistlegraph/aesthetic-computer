import test from 'node:test';
import assert from 'node:assert/strict';
import { showCamera, showPhase, cutAt, mayLeave, riseLeft, SHOW } from '../death-show.mjs';

const show = { at: 0, spot: { x: 10, y: 0, z: -4 }, from: { x: 10, y: 1.6, z: -4, yaw: 0, pitch: 0 }, cuts: true };

test('the death is watched at once, where the body fell: the eye does not come down from heaven on to it', () => {
  assert.equal(SHOW.fall, 0);
  assert.equal(showPhase(show, 0), 'watch');
  const watch = showCamera(show, 500, { x: 12, y: 0, z: -4 });
  assert.equal(watch.reveal, null);
  assert.ok(Math.abs(Math.hypot(watch.camera.x - 12, watch.camera.z + 4) - SHOW.back) < 1e-6, 'round the body as it was');
});

test('a body whose death was watched comes back down from the sky at its spawn', async () => {
  const { Match } = await import('../match.mjs');
  const m = new Match(), seat = m.join();
  for (let k = 0; k < 3; k++) m.step();
  m.damage(seat, 1000, -1);
  m.linger(seat, true);
  m.linger(seat, false);
  for (let k = 0; k < 300 && !m.seats[seat].player.alive; k++) m.step();
  assert.equal(m.seats[seat].player.alive, true);
  if (!m.arena) assert.ok(m.seats[seat].player.skyEntry || m.seats[seat].player.respawnTick < m.tick, 'dropped in from the sky');
});

test('the cuts play round, and the body may stand once they have played through', () => {
  const cuts = [{ start: 0, end: 30, rate: 1 }, { start: 30, end: 45, rate: 0.5 }]; // 1 s + 1 s at 30 Hz
  assert.equal(cutAt(cuts, 30, 0.5).tick, 15);
  assert.equal(cutAt(cuts, 30, 1.5).n, 1);
  assert.equal(cutAt(cuts, 30, 2.5).lap, 1);
  const watching = SHOW.fall + 100;
  assert.equal(mayLeave(show, watching, 0), false);
  assert.equal(mayLeave(show, watching, 1), true);
});

test('a body whose death is being watched stays down until it asks to stand (or the most has gone by)', async () => {
  const { Match } = await import('../match.mjs');
  const { HZ } = await import('../world.mjs');
  const m = new Match(), seat = m.join();
  for (let k = 0; k < 3; k++) m.step();
  m.damage(seat, 1000, -1);
  assert.equal(m.seats[seat].player.alive, false);
  m.linger(seat, true);
  for (let k = 0; k < HZ * 5; k++) m.step();
  assert.equal(m.seats[seat].player.alive, false, 'still down while watched');
  m.linger(seat, false);
  for (let k = 0; k < HZ * 3 && !m.seats[seat].player.alive; k++) m.step();
  assert.equal(m.seats[seat].player.alive, true, 'stands when it asks');
  m.linger(seat, true);
  assert.equal(m.seats[seat].lingerUntil || 0, 0, 'a body standing cannot be held down');
  m.damage(seat, 1000, -1);
  m.linger(seat, true);
  for (let k = 0; k < HZ * 33 && !m.seats[seat].player.alive; k++) m.step();
  assert.equal(m.seats[seat].player.alive, true, 'stands after the most all the same');
});

test('the body stands by itself eight seconds after the eye lands, and the eye cuts between three places meanwhile', () => {
  const show = { at: 0, spot: { x: 0, y: 0, z: 0 }, from: { x: 0, y: 1.6, z: 0, yaw: 0, pitch: 0 } };
  assert.equal(SHOW.watch, 8000);
  assert.equal(riseLeft(show, 0), SHOW.watch, 'the count waits for the eye to land');
  assert.equal(riseLeft(show, SHOW.fall + 3000), 5000);
  assert.equal(riseLeft(show, SHOW.fall + SHOW.watch + 50), 0);
  const heights = [0, 1, 2].map((n) => showCamera(show, SHOW.fall + SHOW.shot * n + 100).camera.y);
  assert.equal(new Set(heights.map((y) => y.toFixed(1))).size, 3, 'three different places');
});
