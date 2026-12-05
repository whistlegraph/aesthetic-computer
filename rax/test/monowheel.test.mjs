import assert from 'node:assert/strict';
import test from 'node:test';
import { Match } from '../match.mjs';
import { trickHints } from '../trick-hud.mjs';
import { boardable } from '../bike.mjs';
import { isMonowheel, wheelDrive, WHEEL_BAYS } from '../monowheel.mjs';
import { CFG, move, spawn, STAGE_HALF, slabOf } from '../world.mjs';
import { bowlHeight } from '../skate-bowl.mjs';

const standing = () => ({
  ...spawn(0),
  x: 0,
  y: CFG.eyeHeight,
  z: 0,
  yaw: 0,
  pitch: 0,
});
const board = {
  id: 'monowheel-1',
  x: 0,
  y: CFG.eyeHeight,
  z: 0,
  yaw: 0,
  rider: -1,
};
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
    const cmd = {
      yaw: 0, fwd: 1,
      right: i > 45 && i < 75 ? 0.7 : 0,
      buttons: i === 109 ? 1 : 0,
    };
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
    server.x < -1 && server.z > 5 && (server.yaw < 1 || server.yaw > 359),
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
  assert.equal(wheels.length, WHEEL_BAYS.filter(isMonowheel).length);
  const wheel = wheels[0];
  for (const seat of [a, b]) Object.assign(m.seats[seat].player, { x: wheel.x, z: wheel.z + 0.1 });
  // Leave only the contested vehicle within either player's reach.
  for (const b of m.bikes) if (b !== wheel) b.x += 8;
  for (const seat of [a, b])
    m.input(seat, [{ seq: 1, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0, bike: true }]);
  m.step();
  assert.equal(wheel.rider, a);
  assert(m.snapshot().players[a].monowheel);
  assert(!m.snapshot().players[b].monowheel);
  assert.equal(boardable(m.snapshot().bikes, m.seats[b].player), null);
  const bank = { x: 12, z: 0 };
  Object.assign(m.seats[a].player, {
    ...bank,
    y: bowlHeight(12, 0, STAGE_HALF) + CFG.eyeHeight,
  });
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
    const bank = {
      ...board,
      x,
      y: bowlHeight(x, 0, STAGE_HALF) + CFG.eyeHeight,
      yaw,
    };
    let p = advance(standing(), { bike: true }, [flat], STAGE_HALF, bank);
    p = {
      ...p,
      vx: Math.sin((yaw * Math.PI) / 180) * 5,
      monowheel: { ...p.monowheel, speed: 5 },
    };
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

test('pumping follows travel through curved banks, adds nothing on flat or in air, and keeps excess downhill speed', () => {
  const p = { ...standing(), vx:0, vz:12, onGround:true, monowheel:{speed:12} };
  const roll = (grade, duck, ground = true, fwd = 0) =>
    wheelDrive({...p, onGround:ground}, {yaw:0, fwd, duck}, 1/60, grade).state.speed;
  assert.equal(roll(0,true), roll(0,false));
  assert.equal(roll(-.7,true,false), roll(-.7,false,false));
  assert(roll(-.7,true) > roll(-.7,false) && roll(-.7,false) > 12);
  assert(roll(.7,false) < 12 && roll(.7,true) > roll(.7,false));
  assert(roll(-.7,false,true,1) > 12, 'holding a push leaves descent speed above cruise');
  assert.equal(wheelDrive({...p, vx:0,vz:0,monowheel:{speed:0}}, {duck:true},1/60,-.7).state.speed,
    wheelDrive({...p, vx:0,vz:0,monowheel:{speed:0}}, {},1/60,-.7).state.speed);
});

test('steering follows camera-relative points and the camera orbits independently on a coast', () => {
  let p = advance(standing(), {bike:true}, [], 180, board);
  const step = (yaw,fwd,right,n) => { for(let i=0;i<n;i++) p = advance(p,{yaw,fwd,right}); };
  step(90,0,1,70);
  assert(Math.abs(p.yaw) < 1 && p.z > 4, 'screen right from an east-facing camera points north');
  const from = p.yaw;
  step(235,0,0,5);
  assert.equal(p.yaw,from,'orbiting a coasting board never steers');
  step(235,1,0,1);
  assert(p.yaw > 350 && p.yaw < 360, 'first tick carves toward the new heading');
  step(235,1,0,90);
  assert(Math.abs(p.yaw - 235) < .1);
});

test('turbo feedback leaves the mount controls clear', () => {
  const p = {
    ...standing(),
    bike: true,
    monowheel: { speed: 0, turbo: false },
  };
  assert.deepEqual(trickHints(p, 'pad'), []);
  p.monowheel.speed = 7;
  assert.deepEqual(trickHints(p, 'pad'), ['hold speed for turbo']);
  p.monowheel.turbo = true;
  assert.deepEqual(trickHints(p, 'pad'), ['turbo']);
});

// (The skateboard is pushed and pumped instead, and steered off the line: test/skateboard.test.mjs.)
for (const type of ['monowheel'])
  test(type + ' captures a chord, airs at both lips and escapes', () => {
    const slab = { ...slabOf(STAGE_HALF), round: STAGE_HALF };
    const at = { ...board, id: type + '-1', x: 6, z: 2, yaw: 90 };
    let live = advance(standing(), { bike: true }, [slab], STAGE_HALF, at);
    let predicted = advance(standing(), { bike: true }, [slab], STAGE_HALF, [
      at.id,
      at.x,
      at.y,
      at.z,
      at.yaw,
      -1,
      -1,
    ]);
    let airs = 0,
      apex = 0,
      escaped = false;
    for (let i = 0; i < 315; i++) {
      const before = live;
      const cmd = { yaw: live.monowheel.pipe?.yaw ?? 90, fwd: 1, right: live.monowheel.pipe ? 0.6 : 0 };
      live = advance(live, cmd, [slab], STAGE_HALF);
      // A reconnect has the player's plain JSON from a snapshot.
      if (i === 85) predicted = JSON.parse(JSON.stringify(live));
      else predicted = advance(predicted, cmd, [slab], STAGE_HALF);
      assert.deepEqual(live, predicted);
      const ride = live.monowheel;
      assert.equal(ride.type, type);
      assert(Math.abs(live.z - at.z) < 1e-6, 'holds lane while carving is locked');
      if (ride.pipe?.air) {
        apex = Math.max(apex, live.y);
        if (!before.monowheel.pipe?.air) {
          airs++;
          assert(Math.sign(live.x) === (airs === 1 ? 1 : -1));
          assert.deepEqual(trickHints(live, 'pad'), ['pipe locked · [B] exit']);
        }
        if (!escaped && !live.onGround) {
          let out = advance(live, { duck: true, fwd: 1, right: 1 }, [slab], STAGE_HALF);
          assert(!out.monowheel.pipe && out.monowheel.escape > 0.8);
          assert(Math.hypot(out.vx, out.vz) > 3, 'escape carries horizontal momentum');
          const startYaw = out.yaw;
          for (let k = 0; k < 7; k++) out = advance(out, { fwd: 1, right: 1 }, [slab], STAGE_HALF);
          assert(!out.monowheel.pipe && out.yaw !== startYaw);
          escaped = true;
        }
      }
    }
    assert.equal(airs, 2);
    assert(apex > CFG.eyeHeight + 2.5);
    assert(escaped && live.monowheel.pipe && live.yaw === 90);
  });

test('capturing the pipe requires a moving board across an active bowl bank', async () => {
  const { wheelDrive } = await import('../monowheel.mjs');
  const p = {
    ...standing(),
    x: 11,
    z: 0,
    vx: 6,
    vz: 0,
    yaw: 90,
    onGround: true,
    monowheel: { speed: 6 },
  };
  const cmd = { fwd: 1 };
  const step = (at, half = STAGE_HALF, input = cmd) => wheelDrive(at, input, 1 / 60, 0, half).state;
  assert(step(p).pipe);
  for (const place of [{ x: 5 }, { vx: 1 }, { yaw: 0 }, { onGround: false }])
    assert(!step({ ...p, ...place }).pipe);
  assert(!step(p, 0).pipe);
  assert(!step(p, STAGE_HALF, { ...cmd, right: 1 }).pipe);
  assert(step(p, STAGE_HALF, { ...cmd, duck: true }).pipe);
});

test('house pickup codes distinguish loose tools, moored boats and boardable vehicles', async () => {
  const {chalkFor,nadesFor}=await import('../armory.mjs');
  const {boardObject}=await import('../board-models.mjs');
  const {mooredBoats,berths}=await import('../basement.mjs');
  const {rideSource}=await import('../ride-geometry.mjs');
  const {sourceGeometry}=await import('../object-language.mjs');
  const objects=[...chalkFor('origin'),...nadesFor('origin')];
  assert.deepEqual(objects.map(o=>[o.code,o.first]),[...Array(7).fill(['vwh','$vwh']),['3mv','$3mv'],['5sn','$5sn'],['dwz','$dwz']]);
  for(const [type,code] of [['monowheel','6oj'],['skateboard','mq3'],[null,'te7']]){
    const row=['vehicle',0,1.7,0,0,-1];
    assert.equal(boardObject(row,type,1.7).code,code);
    row[5]=2;
    assert.equal(boardObject(row,type,1.7),null);
  }
  assert.deepEqual(mooredBoats([{...berths[0],boat:true}]).map(b=>[b.id,b.code]),[['rowboat-2','7sl']]);
  for(const type of ['rowboat','hoverbike']) assert(sourceGeometry({source:rideSource(type)}).boxes.length>3);
});
