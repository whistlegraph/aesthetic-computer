import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { BowlPaint, LocalBowlPaint, PAINT_SIZE, PAINT_TILE, keyOf } from '../bowl-paint.mjs';
import { bowlHeight, washNozzle } from '../skate-bowl.mjs';
import { paintScale } from '../bowl-surface.mjs';
import { command } from '../net.mjs';
import { CFG, STAGE_HALF, slabOf } from '../world.mjs';

const mid = PAINT_SIZE / 2;
function sample(map,u,v) {
  const bytes = map.tiles.get(keyOf(u,v))?.bytes;
  const i = ((v & 31)*PAINT_TILE+(u & 31))*4;
  return bytes ? [...bytes.slice(i,i+4)] : [0,0,0,0];
}

test('wave nozzles clear locally or push pigment across a tile seam and peers converge', () => {
  const m = new Match();
  m.washAshore(1);
  const cans = m.waveItems.filter(o=>!o.noodle); // (🍝 the wave's noodles come with them: noodle.test.mjs)
  assert.deepEqual(cans.map(c=>washNozzle(c.id).name),['acid','pressure washer','wide rinse']);
  const p = {seat:0,x:-2,y:1,z:0}, point = {x:0,y:0,z:0};
  for (const object of cans) {
    const can = {...object}, paint = m.bowlPaint = new BowlPaint(), peer = new LocalBowlPaint();
    paint.pixel(mid-1,mid,0xfa2481,193);
    paint.pixel(mid+40,mid,0x112233,255);
    paint.finish();
    for (const id of paint.tiles.keys()) peer.apply(paint.packet(id));
    const revision = paint.revision;
    m.spray(can,p,point,1,true);
    assert.ok(paint.revision>revision);
    assert.deepEqual(sample(paint,mid-1,mid),[0,0,0,0]);
    assert.deepEqual(sample(paint,mid+40,mid),[17,34,51,255]);
    const pushed = washNozzle(can.id).push>0;
    assert.deepEqual(sample(paint,mid+9,mid),pushed ? [250,36,129,193] : [0,0,0,0]);
    for (const [id,tile] of paint.tiles) {
      peer.apply(paint.packet(id));
      assert.deepEqual(peer.tiles.get(id).bytes,tile.bytes);
    }
    m.spray(can,p,point,2);
    assert.ok(sample(paint,mid,mid)[3]>0,'switching back immediately paints');
    m.spray(can,p,null);
    assert.equal(can.sprayTip,undefined);
  }
});

test('the pressure washer moves wet ink uphill on the negative side of the bank', () => {
  const m = new Match(), paint=m.bowlPaint=new BowlPaint();
  m.washAshore(1);
  const can = {...m.waveItems[1]}, nozzle = washNozzle(can.id);
  const x = -13.52, r = Math.abs(x), scale=paintScale(r)*PAINT_SIZE/28;
  const point = {x,y:bowlHeight(x,0,14),z:0};
  const u = Math.floor(mid+x*scale);
  assert.ok(u<0);
  paint.pixel(u,mid,0xf04411,181);
  paint.finish();
  m.spray(can,{seat:0,x:-12,y:point.y,z:0},point,1,true);
  assert.deepEqual(sample(paint,u,mid),[0,0,0,0]);
  assert.deepEqual(sample(paint,u-Math.round(nozzle.push*scale),mid),[240,68,17,181]);
});

test('alternate spray uses validated commands and cannot clear through air or beyond reach', () => {
  const m = new Match();
  m.half=STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls([{...slabOf(STAGE_HALF),ship:true,round:STAGE_HALF}]);
  m.now=()=>Date.UTC(2026,11,13);
  m.washAshore(1);
  const object=m.waveItems[0];
  m.setObjects([object]);
  const seat=m.join(), can=m.items.get(object.id);
  can.holder=seat;
  Object.assign(m.seats[seat].player,{x:0,y:CFG.eyeHeight,z:-2,onGround:true,vx:0,vy:0,vz:0});
  const paint=m.bowlPaint=new BowlPaint();
  paint.pixel(mid,mid,0xff0000,255);
  paint.finish();
  let seq=0;
  const step=chalk=>{
    const c=command({seq:++seq,buttons:0,yaw:0,pitch:-35,fwd:0,right:0,use:true,repeatUse:true,chalk});
    m.input(seat,[c]);
    m.step();
  };
  const at={x:0,y:0,z:0};
  step({...at,air:true,y:2});
  step({...at,z:11});
  assert.equal(sample(paint,mid,mid)[3],255);
  step(at);
  assert.equal(sample(paint,mid,mid)[3],0);
  assert.equal(can.sprayTip.ink,washNozzle(can.id).ink);
});
