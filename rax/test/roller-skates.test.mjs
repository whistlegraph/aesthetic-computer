import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { CFG, DT, STAGE_HALF, move, slabOf } from '../world.mjs';
import { WALK, walkBoxes } from '../bowl-walk.mjs';
import { WASH_AT, SEA_PERIOD } from '../bowl-ship.mjs';
import { steppedOn, clearOfBoards } from '../bike.mjs';
import { isRollerSkates } from '../monowheel.mjs';
import { skateDrive } from '../skateboard.mjs';
import { boardObject } from '../board-models.mjs';
import { trickHints } from '../trick-hud.mjs';
import { poseSkateboard } from '../skateboard-model.mjs';

function court() {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls([{...slabOf(STAGE_HALF), round:STAGE_HALF, ship:true}, ...walkBoxes()]);
  m.soccer = true;
  m.onWaveItems = items => m.setObjects(items);
  m.now = () => Date.UTC(2026,11,13) + 75000;
  return m;
}

test('wave gear stays separated on the rim through arrival and replacement', () => {
  const m = court();
  m.wristMode = 'pickup';
  m.random = () => 0;
  for (let cycle=0; cycle<12; cycle++) {
    m.washAshore(cycle);
    m.washWrist(WASH_AT + cycle*SEA_PERIOD);
    for (const age of [0, 3, 8]) {
      m.driftAshore(age);
      const gear = [...m.items.values(), ...m.bikes.filter(b=>b.washed)];
      assert.equal(gear.length, 8); // (🍝 two pool noodles with every wave: noodle.mjs)
      assert.equal(gear.filter(isRollerSkates).length, 1);
      for (const [i,o] of gear.entries()) {
        const r = Math.hypot(o.x,o.z);
        assert.ok(r > WALK.inner && r < WALK.railAt && o.y >= WALK.y);
        assert.ok(gear.slice(i+1).every(b=>Math.hypot(o.x-b.x,o.z-b.z)>2));
      }
    }
  }
});

test('prediction and match equip the same pair, keep it over a wave and release it once', () => {
  const m = court(), seat = m.join();
  m.washAshore(0);
  m.driftAshore(9);
  const pair = m.bikes.find(isRollerSkates);
  const row = m.snapshot().bikes.find(isRollerSkates);
  const p = Object.assign(m.seats[seat].player, {x:pair.x,y:pair.y,z:pair.z,
    onGround:true, skyEntry:false, swimming:false, vx:0, vy:0, vz:1});
  assert.equal(steppedOn([row],p), row);
  assert.equal(boardObject(row,'skateboard',CFG.eyeHeight).name,'Roller skates');
  const cmd = {seq:1, yaw:0, pitch:0, buttons:0, bike:true, fwd:1, right:0};
  const predicted = move(p,cmd,[],0,m.walls,false,null,m.half,row);
  assert.equal(predicted.monowheel.skates,true);
  m.input(seat,[cmd]);
  m.step();
  assert.equal(pair.rider,seat);
  assert.deepEqual(m.seats[seat].player.monowheel,predicted.monowheel);
  m.input(seat,[{...cmd,seq:2,bike:false}]);
  m.step();
  assert.equal(m.snapshot().players[seat].monowheel.skates,true);
  m.washAshore(1);
  assert.ok(m.bikes.includes(pair));
  assert.equal(m.bikes.filter(isRollerSkates).length,2);
  m.input(seat,[{...cmd,seq:3}]);
  m.step();
  assert.equal(pair.rider,-1);
  assert.ok(!m.seats[seat].player.bike && !pair.coast);
  const loose = m.snapshot().bikes.find(b=>b[0]===pair.id);
  assert.ok(!clearOfBoards([loose],pair));
  assert.equal(steppedOn([loose],{...pair,onGround:true,vz:1}),null);
  m.washAshore(2);
  assert.equal(m.bikes.filter(isRollerSkates).length,1);
});

test('quads carve tighter at speed and render two boots with eight grounded wheels', () => {
  const turn = skates => skateDrive({x:0,z:0,vx:20,vz:0,yaw:90,onGround:true,
    monowheel:{type:'skateboard',skates,speed:20}}, {right:1,fwd:0,buttons:0}, DT);
  assert.ok(turn(true).cmd.yaw < turn(false).cmd.yaw);
  assert.deepEqual(trickHints({alive:true,onGround:false,monowheel:turn(true).state},'keys'), []);
  const parts = [];
  poseSkateboard((...args)=>parts.push(args),0,0,0,0,0,{skates:true});
  assert.equal(parts.length,10);
  assert.equal(parts[0][0],parts[5][0]);
  assert.ok(parts[1][1] > parts[6][1]);
  assert.equal(parts.filter(part=>part[0]===parts[1][0] && Math.abs(part[2]-.07)<1e-6).length,8);
});
