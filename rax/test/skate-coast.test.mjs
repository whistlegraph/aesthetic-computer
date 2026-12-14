import assert from 'node:assert/strict';
import test from 'node:test';
import { Match } from '../match.mjs';
import { CFG, HZ, slabOf, STAGE_HALF } from '../world.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { hopAt } from '../bike.mjs';
import { sampleSkateboards } from '../net.mjs';
import { SnapshotClock } from '../presentation.mjs';

function dismount(speed, { z = 0, yaw = 0, height = 0, vy = 0, jump = false, walls = [], round = STAGE_HALF } = {}) {
  const match = new Match();
  match.setStageScheme('practice');
  match.half = STAGE_HALF;
  match.setWalls([{ ...slabOf(STAGE_HALF), ship: false, round }, ...walls]);
  const seat = match.join();
  const home = { x: 0, y: CFG.eyeHeight, z: 0, yaw: 0 };
  const board = { id: 'skateboard-wave-1', ...home, home, rider: seat, lidAt: -999 };
  match.bikes.push(board);
  const y = CFG.eyeHeight + bowlHeight(0, z, STAGE_HALF) + height;
  Object.assign(match.seats[seat].player, {
    x: 0, y, z, yaw, vx: 0, vy, vz: speed, onGround: !height, bike: true,
    monowheel: { type: 'skateboard', speed, roll: 0 },
  });
  match.input(seat, [{ seq: 1, yaw, pitch: 0, fwd: 0, right: 0, bike: true, buttons: jump ? 1 : 0, jumpPressed: jump }]);
  match.step();
  assert.equal(board.rider, -1);
  assert.equal(match.seats[seat].player.bike, false);
  return { match, seat, board };
}

test('jumping off or stepping aside leaves the deck rolling in its original direction', () => {
  for (const speed of [6, -6]) {
    const { match, board } = dismount(speed, { jump: speed > 0 });
    for (let i = 1; i < HZ; i++) match.step();
    const row = match.snapshot().bikes.find(b => b[0] === board.id);
    assert.equal(row[5], -1);
    assert.equal(row[1], 0);
    assert.ok(row[3] * Math.sign(speed) > 4 && Math.abs(row[3]) < 5, 'coasts with empty-board drag');
    assert.ok(row[7].onGround && row[7].speed * Math.sign(speed) > 3 && Math.abs(row[7].speed) < 3.5);
    assert.equal(row[2], CFG.eyeHeight);
    for (let i = 0; i < 5 * HZ; i++) match.step();
    assert.ok(Math.abs(board.z) > 8 && Math.abs(board.z) < 9);
    assert.equal(board.coast, undefined);
    assert.equal(match.snapshot().bikes.find(b => b[0] === board.id).length, 7, 'stopped board drops its voice');
  }
});

test('an airborne board retains its arc and rolls on after landing', () => {
  const { match, board } = dismount(4, { height: 1, vy: 5 });
  assert.ok(board.y > CFG.eyeHeight + 1);
  const row = () => match.snapshot().bikes.find(b => b[0] === board.id);
  assert.equal(hopAt(row(), {}), null);
  assert.equal(row()[7].onGround, false);
  assert.equal(row()[7].speed, 4);
  for (let i = 0; i < HZ; i++) match.step();
  assert.ok(Math.abs(board.y - CFG.eyeHeight) < .01);
  assert.ok(board.z > 3);
  assert.equal(row()[7].onGround, true);
});

test('an empty deck advances every frame when snapshots arrive four at a time', () => {
  const { match, board } = dismount(-6);
  const clock = new SnapshotClock(), history = [], shown = [];
  for (let frame = 0; frame < 120; frame++) {
    const now = frame * 1000 / (2 * HZ);
    if (frame % 8 === 0) {
      for (let i = 0; i < 4; i++) {
        match.step();
        const snap = match.snapshot();
        history.push(snap);
        clock.receive(snap.tick, now);
      }
    }
    const tick = clock.sample(now);
    const row = sampleSkateboards(history, tick).find(b => b[0] === board.id);
    if (tick >= history[0].tick) shown.push(row[3]);
  }
  assert.ok(shown.length > 100);
  for (let i = 1; i < shown.length; i++) {
    const step = shown[i-1] - shown[i];
    assert.ok(step > 0 && step < .065, 'one smooth reverse step: ' + step);
  }
});

test('only loose skateboard poses blend, by ID and across north, without changing the snapshots', () => {
  const a = ['skateboard-wave-2',1,2,3,359,-1,1];
  const b = [a[0],1.4,2.2,2.6,1,-1,3,{speed:5}];
  const bike = ['bike-1',0,0,0,0,-1,-1];
  const history = [{tick:10,bikes:[a,bike]}, {tick:12,bikes:[bike,b]}];
  const original = structuredClone(history);
  const [other, deck] = sampleSkateboards(history,11);
  assert.equal(other,bike);
  assert.deepEqual(deck,[a[0],1.2,2.1,2.8,360,-1,3,b[7]]);
  assert.deepEqual(history,original);
  assert.deepEqual(sampleSkateboards([...history,history[1]],11)[1],deck);
  assert.equal(sampleSkateboards(history,13)[1],b);
  assert.equal(sampleSkateboards([...history,{tick:13}],11),undefined);
});

test('a mount, release or return home never slides across the court', () => {
  const id = 'skateboard-1';
  const at = (tick,x,rider=-1) => ({tick,bikes:[[id,x,2,0,0,rider,-1]]});
  const ride = at(10,0,1), release = at(11,.1), rolling = at(12,.2);
  assert.equal(sampleSkateboards([ride,release,rolling],9)[0][1],.1);
  assert.equal(sampleSkateboards([rolling,at(13,.3,0)],12)[0][5],0);
  assert.equal(sampleSkateboards([rolling,at(13,10)],12.5)[0][1],10);
});

test('walking onto the coasting deck gives control back to the rider', () => {
  const { match, board, seat } = dismount(4);
  for (let i = 0; i < HZ; i++) match.step();
  Object.assign(match.seats[seat].player, {
    x: board.x, y: board.y, z: board.z, onGround: true, vx: 3, vy: 0, vz: 0,
  });
  const z = board.z;
  for (let seq = 2; seq < 14; seq++) {
    match.input(seat, [{ seq, yaw: 90, pitch: 0, fwd: 0, right: 0, bike: seq === 2, buttons: 0 }]);
    match.step();
  }
  assert.equal(board.rider, seat);
  assert.equal(typeof match.snapshot().bikes.find(b => b[0] === board.id)[7], 'number', 'hop replaces coast');
  assert.ok(board.x > .3 && Math.abs(board.z - z) < .01);
});

test('a board left sideways at rest turns downhill and rolls onto the court', () => {
  for (const yaw of [90, 270]) {
    const { match, board } = dismount(0, { z: 12.7, yaw });
    for (let i = 0; i < HZ; i++) match.step();
    assert.ok(Math.hypot(board.x, board.z) < 10, String(board.z));
    assert.equal(board.y, CFG.eyeHeight);
    assert.equal(board.rider, -1);
  }
});

test('a loose skateboard wakes on a bank but stays parked on flat ground', () => {
  const { match, board } = dismount(0);
  const z = 12.7, y = CFG.eyeHeight + bowlHeight(0, z, STAGE_HALF);
  const loose = { id: 'skateboard-wave-2', x: 0, y, z, yaw: 90, vy: 0, rider: -1, lidAt: -999 };
  match.bikes.push(loose);
  for (let i = 0; i < HZ; i++) match.step();
  assert.ok(loose.y < y - 1 && loose.z < z - 2);
  assert.equal(board.z, 0);
});

test('an empty deck rolls back down the bowl without pumping itself higher', () => {
  const { match, board } = dismount(11, { z: 10.2 });
  let peak = 0;
  for (let i = 0; i < HZ * 2; i++) {
    match.step();
    peak = Math.max(peak, board.y - CFG.eyeHeight);
  }
  assert.ok(peak > 1.5 && peak < 1.75, String(peak));
  assert.ok(board.z < 9);
});

test('a slow board comes to rest and a fast one cannot pass through a wall', () => {
  for (const speed of [.2, 40]) {
    const { match, board } = dismount(speed, {
      round: 0,
      walls: [{ type: 'box', xMin: -2, xMax: 2, zMin: 2, zMax: 2.1, yMin: 0, yMax: 2 }],
    });
    for (let i = 0; i < 3 * HZ; i++) match.step();
    assert.ok(board.z > .1 && board.z < 2, String(board.z));
    const stopped = board.z;
    for (let i = 0; i < HZ; i++) match.step();
    assert.equal(board.z, stopped);
  }
});
