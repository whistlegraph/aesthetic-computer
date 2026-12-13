import test from 'node:test';
import assert from 'node:assert/strict';
import {Match} from '../match.mjs';
import {BowlPaint} from '../bowl-paint.mjs';
import {sprayFor} from '../armory.mjs';
import {CFG, STAGE, STAGE_HALF, slabOf} from '../world.mjs';
import {SPRAY_INK, SPRAY_REACH} from '../skate-bowl.mjs';
import {SEA_PERIOD, WASH_AT, breaker} from '../bowl-ship.mjs';

function coverage(paint) {
  let pixels=0, opacity=0;
  for (const {bytes} of paint.tiles.values()) for (let i=3;i<bytes.length;i+=4) {
    if (!bytes[i]) continue;
    pixels++;
    opacity+=bytes[i];
  }
  return {pixels,opacity};
}

test('distance widens a pass, pressure and repeat dabs build opacity',()=>{
  const dab=(distance,pressure,count=1)=>{
    const paint=new BowlPaint();
    for(let i=0;i<count;i++) paint.spray(null,{x:0,z:0,pressure},SPRAY_INK,i,distance);
    return coverage(paint);
  };
  const near=dab(2,1);
  assert.ok(near.pixels>0 && dab(6,1).pixels>near.pixels*2);
  assert.ok(dab(2,.5).opacity<near.opacity);
  assert.ok(dab(2,1,3).opacity>near.opacity);
});

test('walk on, paint only reachable marble, release, wash and drop',()=>{
  const m=new Match(), [object]=sprayFor(STAGE);
  m.half=STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls([{...slabOf(STAGE_HALF),ship:true,round:STAGE_HALF}]);
  m.bowlPaint=new BowlPaint();
  m.setObjects([object]);
  const seat=m.join(), can=m.items.get(object.id);
  let age=WASH_AT-.5, seq=0;
  m.now=()=>Date.UTC(2026,11,13)+age*1000;
  const step=(chalk,drop=false)=>{
    m.input(seat,[{seq:++seq,buttons:0,yaw:0,pitch:-35,fwd:0,right:0,chalk,drop}]);
    m.step();
  };
  const p=m.seats[seat].player;
  const point={x:object.x,y:0,z:object.z+4};
  Object.assign(p,{x:object.x,z:object.z,y:CFG.eyeHeight,onGround:true,vx:0,vy:0,vz:0});
  assert.equal(m.bowlChalk(p,point),null);
  step();
  assert.equal(can.holder,seat);
  for (const bad of [{y:1},{z:object.z+SPRAY_REACH},{pressure:0}]) step({...point,...bad});
  assert.equal(m.bowlPaint.tiles.size,0);
  step(point);
  assert.ok(m.snapshot().items.find(it=>it.id===can.id).sprayTip);
  const dab=coverage(m.bowlPaint);
  assert.ok(dab.pixels>0);
  for (let i=0;i<15;i++) m.step(); // a slow frame without a release
  step({...point,x:point.x+1});
  assert.ok(coverage(m.bowlPaint).pixels>dab.pixels*2);
  assert.equal(m.chalk[seat].length,0);
  step();
  assert.ok(!can.sprayTip);
  step(point);
  age=WASH_AT+.1;
  step();
  assert.equal(m.bowlPaint.tiles.size,0);
  step(point);
  step(null,true);
  assert.equal(can.holder,-1);
  assert.ok(!can.sprayTip);
});

test('once a minute the incoming crest towers above the lip',()=>{
  assert.equal(SEA_PERIOD,60);
  assert.ok(breaker(4,0).height>13);
});
