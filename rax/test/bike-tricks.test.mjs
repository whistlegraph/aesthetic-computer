import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { command, reconcile } from '../net.mjs';
import { move, spawn } from '../world.mjs';

const riding = () => ({ ...spawn(0), x: 0, y: 6, z: 0, bike: true, onGround: false });
const input = (seq, right, extra) => command({ seq, right, yaw: 0, pitch: 0, fwd: 0, buttons: 0, ...extra });
const rest = count => Array(count).fill(0);
const flicks = [1, 0, -1, 0, 1];
function travel(axes, player = riding(), walls = []) {
  return axes.reduce((p, axis, i) => move(p, input(i + 1, axis), [], i / 60, walls, false, null, 100), player);
}

test('double-flick dashes sideways with real displacement and never stacks or passes through a wall', () => {
  for (const side of [-1, 1]) {
    const axes = [side, ...rest(3), side];
    const p = travel(axes);
    assert.deepEqual(p.bikeAward, { name: 'Side Dash', seq: axes.length });
    assert.ok(-side * p.vx > 17 && -side * p.x > .25);
    assert.equal(travel([side, ...rest(2), side]).bikeAward, undefined, 'stick noise cannot rearm');
    assert.equal(travel([side, ...rest(20), side]).bikeAward, undefined, 'late second press');
    assert.equal(travel(Array(45).fill(side)).bikeAward, undefined, 'held steering');
    assert.equal(travel([side, ...rest(3), -side]).bikeAward, undefined, 'opposite side');
    assert.deepEqual(travel([...axes, ...rest(3), side]).bikeAward, p.bikeAward, 'dash cooldown');
  }
  const wall = { xMin: -3, xMax: -.6, yMin: 0, yMax: 12, zMin: -5, zMax: 5 };
  const p = travel([1, ...rest(3), 1], riding(), [wall]);
  assert.equal(p.x, 0);
  assert.equal(p.bikeAward, undefined, 'no distance, no award');
});

test('three alternating flicks start the turn; releasing lands a 180 and holding finishes a 360', () => {
  for (const side of [-1, 1]) {
    const sequence = flicks.map(x => x * side);
    const begun = travel(sequence);
    assert.equal(begun.bikeAward, undefined);
    assert.equal(begun.bikeSpinLeft, 171);
    assert.equal(begun.bikeTurn, -9 * side);
    assert.equal(begun.yaw, 0, 'free look stays on its heading');
    assert.equal(travel([...sequence, ...rest(18)]).bikeAward, undefined);
    const half = travel([...sequence, ...rest(19)]);
    assert.deepEqual(half.bikeAward, { name: '180', seq: 5 });
    assert.equal(half.bikeTurn, 180);
    const held = travel([...sequence, ...Array(19).fill(side)]);
    assert.equal(held.bikeSpinLeft, 180);
    assert.equal(held.bikeAward, undefined);
    const full = travel([...sequence, ...Array(39).fill(side)]);
    assert.deepEqual(full.bikeAward, { name: '360', seq: 5 });
    assert.equal(full.bikeTurn, 0);
    assert.equal(move(begun, input(6, 0, { bike: true })).bikeSpinLeft, undefined, 'dismount cancels');
  }
  assert.equal(travel([1, ...rest(17), -1, ...rest(16), 1]).bikeSpinLeft, undefined);
});

test('predicted bike tricks reconcile from an in-progress snapshot and the parked bike retains its heading', () => {
  const match = new Match(), seat = match.join();
  const cmds = [...flicks, ...rest(19)].map((v, i) => input(i + 1, v));
  match.seats[seat].player = riding();
  let predicted = riding(), midway;
  for (const cmd of cmds) {
    match.input(seat, [cmd]);
    match.step();
    predicted = move(predicted, cmd, [], match.tick / 60);
    if (cmd.seq === 8) midway = JSON.parse(JSON.stringify(match.snapshot().players[seat]));
  }
  const final = match.snapshot().players[seat];
  assert.deepEqual(predicted.bikeAward, final.bikeAward);
  assert.equal(predicted.bikeTurn, final.bikeTurn);
  assert.ok(Math.abs(predicted.x - final.x) < 1e-7);
  const replay = reconcile(midway, cmds, 8).player;
  assert.deepEqual(replay.bikeAward, final.bikeAward);
  assert.equal(replay.bikeTurn, 180);
  const bike = match.bikes.find(b => b.rider === seat);
  assert.equal(bike.yaw, 180);
  match.input(seat, [input(25, 0, { bike: true })]);
  match.step();
  assert.equal(bike.rider, -1);
  assert.equal(bike.yaw, 180);
  assert.equal(match.seats[seat].player.bikeTurn, undefined);
});
