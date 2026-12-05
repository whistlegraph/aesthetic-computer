import assert from 'node:assert/strict';
import test from 'node:test';
import { Match } from '../match.mjs';
import { trickHints } from '../trick-hud.mjs';
import { boardable } from '../bike.mjs';
import { isMonowheel, WHEEL_BAYS } from '../monowheel.mjs';
import { CFG, move, spawn, STAGE_HALF, slabOf } from '../world.mjs';
import { bowlHeight } from '../skate-bowl.mjs';

const standing = () => ({ ...spawn(0), x: 0, y: CFG.eyeHeight, z: 0, yaw: 0, pitch: 0 });
const board = { id: 'monowheel-1', x: 0, y: CFG.eyeHeight, z: 0, yaw: 0, rider: -1 };
const advance = (p, cmd = {}, fixed = [], half = 180, boarding) =>
  move(
    p,
    { yaw: 80, pitch: 42, fwd: 0, right: 0, buttons: 0, ...cmd },
    [],
    0,
    fixed,
    false,
    null,
    half,
    boarding
  );

test('prediction from packed board and authoritative board share ground steering, turbo, jump and dismount', () => {
  let server = advance(standing(), { bike: true }, [], 180, board);
  let client = advance(standing(), { bike: true }, [], 180, [board.id, 0, CFG.eyeHeight, 0, 0, -1, -1]);
  let charged = false,
    airborneWithTurbo = false,
    landed = false;
  for (let i = 0; i < 160; i++) {
    const cmd = { fwd: 1, right: i > 45 && i < 75 ? 0.7 : 0, buttons: i === 109 ? 1 : 0 };
    server = advance(server, cmd);
    client = advance(client, cmd);
    assert.deepEqual(client, server);
    if (i < 100) assert.equal(server.y, CFG.eyeHeight, 'looking up cannot fly');
    if (server.monowheel.turbo) charged = true;
    if (!server.onGround && charged && server.monowheel.turbo) airborneWithTurbo = true;
    if (i > 110 && server.onGround) landed = true;
  }
  assert(charged && airborneWithTurbo && landed);
  assert(
    server.x < -4 && server.z > 5 && server.yaw > 290,
    'a right carve turns a forward board toward screen right'
  );
  assert(Math.hypot(server.vx, server.vz) > 10);
  const moving = server;
  server = advance(server);
  assert(server.monowheel.speed > 0 && server.monowheel.speed < moving.monowheel.speed);
  for (let i = 0; i < 500; i++) server = advance(server);
  assert.equal(server.monowheel.turbo, false);
  const off = advance(server, { bike: true });
  assert(!off.monowheel && !off.bike);
});

test('the occupied practice board belongs to one rider and drops into the curved bowl when vacated', () => {
  const m = new Match();
  m.setStageScheme('practice');
  const slab = { ...slabOf(STAGE_HALF), round: STAGE_HALF };
  m.setWalls([slab]);
  m.half = STAGE_HALF;
  const a = m.join(),
    b = m.join();
  const wheels = m.bikes.filter(isMonowheel);
  assert.equal(wheels.length, WHEEL_BAYS.length);
  const wheel = wheels[0];
  for (const seat of [a, b]) Object.assign(m.seats[seat].player, { x: wheel.x, z: wheel.z + 0.1 });
  // The other board is outside both players' reach for this contention check.
  wheels[1].x += 5;
  for (const seat of [a, b])
    m.input(seat, [{ seq: 1, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0, bike: true }]);
  m.step();
  assert.equal(wheel.rider, a);
  assert(m.snapshot().players[a].monowheel);
  assert(!m.snapshot().players[b].monowheel);
  assert.equal(boardable(m.snapshot().bikes, m.seats[b].player), null);
  const bank = { x: 12, z: 0 };
  Object.assign(m.seats[a].player, { ...bank, y: bowlHeight(12, 0, STAGE_HALF) + CFG.eyeHeight });
  m.input(a, [{ seq: 2, yaw: 90, pitch: 0, fwd: 0, right: 0, buttons: 0, bike: true }]);
  for (let i = 0; i < 75; i++) m.step();
  assert.equal(wheel.rider, -1);
  assert(
    Math.abs(wheel.y - (bowlHeight(wheel.x, wheel.z, STAGE_HALF) + CFG.eyeHeight)) < 0.02,
    JSON.stringify({ wheel, slab })
  );
  assert.equal(m.snapshot().bikes.find((row) => row[0] === wheel.id)[5], -1);
  m.setStageScheme('flying-heads');
  m.step();
  assert(!m.bikes.some(isMonowheel));
  m.setStageScheme('practice');
  m.step();
  assert.equal(m.bikes.filter(isMonowheel).length, 2);
});

test('wheel contact follows the bowl while the stick remains level', () => {
  const slab = { ...slabOf(STAGE_HALF), round: STAGE_HALF },
    bank = { ...board, x: 10, z: 0, yaw: 90 };
  let p = advance(standing(), { bike: true }, [slab], STAGE_HALF, bank);
  for (let i = 0; i < 140 && p.x < 12.5; i++) p = advance(p, { fwd: 0.6 }, [slab], STAGE_HALF);
  assert(p.x > 12 && p.y > CFG.eyeHeight + 0.25, JSON.stringify({ x: p.x, y: p.y, slab, p: p.monowheel }));
  assert(Math.abs(p.y - CFG.eyeHeight - bowlHeight(p.x, p.z, STAGE_HALF)) < 0.02);
});

test('gravity carries a coasting board downhill and uphill momentum adds lift to a jump', () => {
  const flat = { ...slabOf(STAGE_HALF), round: STAGE_HALF };
  const course = (x, yaw, jumping = false) => {
    const bank = { ...board, x, y: bowlHeight(x, 0, STAGE_HALF) + CFG.eyeHeight, yaw };
    let p = advance(standing(), { bike: true }, [flat], STAGE_HALF, bank);
    p = { ...p, vx: Math.sin((yaw * Math.PI) / 180) * 5, monowheel: { ...p.monowheel, speed: 5 } };
    return advance(p, { buttons: jumping ? 1 : 0 }, [flat], STAGE_HALF);
  };
  const up = course(12, 90),
    down = course(12, 270),
    level = course(6, 90);
  assert(up.monowheel.slope > 0.15 && down.monowheel.slope < -0.15);
  assert(up.monowheel.speed < level.monowheel.speed && down.monowheel.speed > level.monowheel.speed);
  const rising = course(12, 90, true),
    dropping = course(12, 270, true);
  assert(!rising.onGround && !dropping.onGround);
  assert(rising.vy > course(6, 90, true).vy && rising.vy > dropping.vy + 1);
});

test('turbo feedback leaves the mount controls clear', () => {
  const p = {...standing(), bike:true, monowheel:{speed:0,turbo:false}};
  assert.deepEqual(trickHints(p, 'pad'), []);
  p.monowheel.speed = 7;
  assert.deepEqual(trickHints(p, 'pad'), ['hold speed for turbo']);
  p.monowheel.turbo = true;
  assert.deepEqual(trickHints(p, 'pad'), ['turbo']);
});
