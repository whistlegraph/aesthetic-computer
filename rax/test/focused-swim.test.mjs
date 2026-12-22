import test from 'node:test';
import assert from 'node:assert/strict';
import {move,slabOf,spawn} from '../world.mjs';
import {bowlSurface,drainCurrent,deckWaterLevel,poolCurrent,voyage,SEA_PERIOD,TIP_PEAK,DRAIN_AT,WASH_END,shipBoxes} from '../bowl-ship.mjs';
import {WALK,walkBoxes} from '../bowl-walk.mjs';
import {BowlDye,paintWash} from '../bowl-wash.mjs';
import {model} from '../paint.mjs';

const epoch=Date.UTC(2026,11,13)/1000;
const at=t=>voyage(epoch+t,true);
const walls=[{...slabOf(14),round:14,ship:true},...shipBoxes,...walkBoxes()];
test('focused tides hold a deep pool until the drain bell and spill along the low edge',()=>{
  for (const i of [0,131,42842]) {
    let spill=0;
    for(let t=13;t<DRAIN_AT;t++){
      const c=at(i*SEA_PERIOD+t), {pool}=c.wash;
      const y=bowlSurface(c.wash,0,0);
      assert.ok(y>=1.6 && y<=3.8,t+' pool '+y);
      const low=bowlSurface(c.wash,pool.ux*15,pool.uz*15);
      if(low>WALK.y) spill++;
      assert.equal(deckWaterLevel(c,0,0),y);
      assert.ok(!Number.isFinite(bowlSurface(c.wash,18,0)));
      assert.ok(poolCurrent(c.wash,0,0));
    }
    assert.ok(spill>8);
  }
  assert.equal(voyage(epoch+96).wash.pool,undefined);
});
test('the pool runs down the drain, stays gone, then the next wave refills the bowl',()=>{
  for (const i of [0,131,42842]) {
    // The sea rocks the pool as it falls, so compare a few seconds apart.
    const depths=[46,50,54,WASH_END-.1].map(t=>bowlSurface(at(i*SEA_PERIOD+t).wash,0,0));
    for(let j=1;j<4;j++) assert.ok(depths[j]<depths[j-1],depths.join());
    assert.ok(depths[3]<.1,depths.join());
  }
  const {wash:falling}=at(DRAIN_AT+7), whirl=drainCurrent(falling,3,0);
  assert.ok(whirl.x<-.1 && Math.abs(whirl.z)>.1,'the drain pulls in and round');
  assert.ok(Math.abs(poolCurrent(falling,3,0).x-whirl.x-falling.pool.flow.x)<1e-9);
  const peak=at(TIP_PEAK);
  assert.ok(Math.acos(peak.up[1])>.70);
  assert.equal(bowlSurface(peak.wash,0,0),-Infinity);
  for(const t of [WASH_END,90,TIP_PEAK,SEA_PERIOD-1,SEA_PERIOD+3]) {
    const {wash}=at(t);
    for(let x=-16;x<=16;x++) for(let z=-16;z<=16;z++)
      assert.equal(bowlSurface(wash,x,z),-Infinity);
    assert.equal(poolCurrent(wash,0,0),null);
  }
  assert.ok(bowlSurface(at(SEA_PERIOD+14).wash,0,0)>2);
});
test('strokes can fight an ordinary current, the drain carries an idle swimmer in',()=>{
  const swim=(time,fwd,rcDrive=false)=>{
    const course=at(time),w=course.wash.pool,x=4*w.ux,z=4*w.uz;
    let p={...spawn(0),x,z,y:bowlSurface(course.wash,x,z)+.48,swimming:true,onGround:false,
      yaw:Math.atan2(x,z)*180/Math.PI,...(rcDrive&&{remote:0,rcDrive:true})};
    for(let i=0;i<50;i++) p=move(p,{yaw:p.yaw,pitch:0,fwd,right:0,buttons:0},[],i/60,walls,false,null,14,null,null,course);
    return (p.x-x)*w.ux+(p.z-z)*w.uz;
  };
  assert.ok(swim(30,-1)<0);
  assert.ok(swim(30,0)>0);
  assert.ok(swim(30,1)>swim(30,0));
  assert.equal(swim(30,1,true),swim(30,0));
  const course=at(50);
  let p={...spawn(0),x:4,z:0,y:bowlSurface(course.wash,4,0)+.48,swimming:true,onGround:false};
  for(let i=0;i<50;i++) p=move(p,{yaw:0,pitch:0,fwd:0,right:0,buttons:0},[],i/60,walls,false,null,14,null,null,course);
  assert.ok(Math.hypot(p.x,p.z)<3.8);
});
test('the pool border flag is separate from running the dye clock, meshes remain finite',()=>{
  const dye=new BowlDye();
  assert.equal(dye.picture(null,true).pixels[28],255);
  assert.equal(dye.picture(null,true).pixels[7],0);
  assert.ok(!dye.picture(null).pixels.some(n=>n));
  for(const t of [6,10,13,91,171,180,187,189]) for(const gpu of [false,true]){
    const mesh=model(m=>paintWash(m,at(t),gpu));
    assert.ok(mesh.every(Number.isFinite));
  }
});
