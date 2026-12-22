import assert from 'node:assert/strict';
import test from 'node:test';
import { CFG, move, slabOf, STAGE_HALF } from '../world.mjs';
import { Match } from '../match.mjs';
import { command } from '../net.mjs';
import { hopAt, HOP_FROM, HOP_TO } from '../bike.mjs';
import { isRideBoard, WHEEL_BAYS } from '../monowheel.mjs';

const cmd = (seq, more = {}) => command({ seq, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0, ...more });
test('arrivals in ordinary rooms and the old hangar never park cabins', () => {
  for (const walls of [[], [{lab:true}], [{lift:true}]]) {
    const m = new Match();
    m.setWalls(walls);
    for (let i=0; i<5; i++) m.join();
    m.step();
    assert.deepEqual(m.bikes, []);
    assert.equal(m.snapshot().bikes, undefined);
    m.setStageScheme('practice');
    m.step();
    assert.deepEqual(m.bikes.map(b => b.id), WHEEL_BAYS.map(b => b.id));
  }
});

test('losing a deck in the bowl dismounts the rider without spawning a replacement', () => {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setWalls([{...slabOf(m.half), round:m.half}]);
  m.setStageScheme('practice');
  const seat = m.join(), p = m.seats[seat].player;
  const deck = m.bikes.find(b => b.id.startsWith('skateboard-'));
  Object.assign(p, {x:deck.x, y:deck.y, z:deck.z, onGround:true, vz:1});
  m.input(seat, [cmd(1, {bike:true, fwd:1})]);
  m.step();
  assert.equal(deck.rider, seat);
  const id = m.bikeId;
  m.bikes.splice(m.bikes.indexOf(deck), 1);
  m.step();
  assert.equal(m.bikeId, id);
  assert.ok(!m.seats[seat].player.bike && !m.seats[seat].player.monowheel);
  assert.ok(m.snapshot().bikes.every(isRideBoard));
});

test('legacy rows and rider flags disappear without affecting a mounted monowheel', () => {
  const m = new Match();
  m.setStageScheme('practice');
  const a = m.join(), b = m.join();
  const wheel = m.bikes.find(k => k.id === 'monowheel-1');
  Object.assign(m.seats[a].player, {x:wheel.x, y:wheel.y, z:wheel.z-.5});
  const stood = {...m.seats[a].player};
  m.input(a, [cmd(1, {bike:true})]);
  m.bikes.push({...wheel,id:'bike-@old',rider:b}, {...wheel,id:'bike-9'});
  Object.assign(m.seats[b].player,{bike:true, bikeTurn:90});
  m.step();
  const snap = m.snapshot(), row = snap.bikes.find(k => k[5] === a);
  assert.ok(snap.bikes.every(isRideBoard));
  assert.ok(!snap.players[b].bike && !snap.players[b].bikeTurn);
  assert.equal(row[0],wheel.id);
  assert.deepEqual(row.slice(7), [stood.x,stood.y,stood.z]);
  const hop = t => hopAt([...row.slice(0,6),t,...row.slice(7)], snap.players[a]);
  assert.equal(hop(HOP_FROM).z, stood.z);
  assert.ok(hop((HOP_FROM+HOP_TO)/2).y > stood.y);
  assert.equal(hop(HOP_TO), null);
  m.input(a, [cmd(2, {bike:true})]);
  m.step();
  assert.equal(wheel.rider,-1);
  assert.ok(!m.seats[a].player.bike && m.seats[a].player.vy > 3);
});

test('the room releases the skateboard and agrees with the predicted jump without a sideways kick', () => {
  const g = new Match();
  g.setStageScheme('practice');
  g.half = STAGE_HALF;
  g.setWalls([{ ...slabOf(STAGE_HALF), round: STAGE_HALF }]);
  const seat = g.join(), p = g.seats[seat].player;
  const board = { id:'skateboard-wave-1', x:0, y:CFG.eyeHeight, z:0, yaw:0, rider:seat, lidAt:-999 };
  g.bikes.push(board);
  Object.assign(p, { x: board.x, y: CFG.eyeHeight, z: board.z, yaw: 0, onGround: true,
    bike: true, monowheel: { type: 'skateboard', speed: 6, roll: 0 }, vx: 0, vy: 0, vz: 6 });
  const jump = cmd(1, { bike: true, buttons: 1, jumpPressed: true });
  const predicted = move(p, jump, g.objects, 0, g.walls, false, g.open, g.half);
  g.input(seat, [jump]);
  g.step();
  const actual = g.seats[seat].player;
  assert.equal(board.rider, -1);
  assert.ok(!actual.bike && !actual.monowheel && !actual.onGround && actual.vy > 9);
  for (const key of ['vx', 'vy', 'vz', 'x', 'y', 'z']) assert.equal(actual[key], predicted[key], key);
});
