import test from 'node:test';
import assert from 'node:assert/strict';
import {move,slabOf,spawn} from '../world.mjs';
import {bowlSurface,deckWaterLevel,poolCurrent,voyage,SEA_PERIOD,TIP_AT,TIP_PEAK,SPENT_AT,shipBoxes} from '../bowl-ship.mjs';
import {WALK,walkBoxes} from '../bowl-walk.mjs';
import {BowlDye,paintWash} from '../bowl-wash.mjs';
import {model} from '../paint.mjs';

const epoch=Date.UTC(2026,11,13)/1000;
const at=t=>voyage(epoch+t,true);
const walls=[{...slabOf(14),round:14,ship:true},...shipBoxes,...walkBoxes()];
test('focused tides keep a deep pool between breakers and spill along the low edge',()=>{
  for (const i of [0,131,42842]) {
    let spill=0;
    for(let t=13;t<TIP_AT;t++){
      const c=at(i*SEA_PERIOD+t), {pool}=c.wash;
      const y=bowlSurface(c.wash,0,0);
      assert.ok(y>=1.6 && y<=3.8,t+' pool '+y);
      const low=bowlSurface(c.wash,pool.ux*15,pool.uz*15);
      if(low>WALK.y) spill++;
      assert.equal(deckWaterLevel(c,0,0),y);
      assert.ok(!Number.isFinite(bowlSurface(c.wash,18,0)));
      assert.ok(poolCurrent(c.wash,0,0));
    }
    assert.ok(spill>80);
  }
  assert.equal(voyage(epoch+96).wash.pool,undefined);
});
test('the roll tips out the last water over the lip then the next wave refills the bowl',()=>{
  const peak=at(TIP_PEAK), p=peak.wash.pool;
  assert.ok(Math.acos(peak.up[1])>.70);
  assert.equal(bowlSurface(peak.wash,0,0),-Infinity);
  assert.ok(bowlSurface(peak.wash,p.ux*15,p.uz*15)>WALK.y);
  for(const t of [SPENT_AT,SEA_PERIOD-1,SEA_PERIOD+3]) {
    const {wash}=at(t);
    for(let x=-16;x<=16;x++) for(let z=-16;z<=16;z++)
      assert.equal(bowlSurface(wash,x,z),-Infinity);
    assert.equal(poolCurrent(wash,0,0),null);
  }
  assert.ok(bowlSurface(at(SEA_PERIOD+14).wash,0,0)>2);
});
test('strokes can fight an ordinary current, the big roll carries an idle swimmer down',()=>{
  const swim=(time,fwd,rcDrive=false)=>{
    const course=at(time),w=course.wash.pool,x=4*w.ux,z=4*w.uz;
    let p={...spawn(0),x,z,y:bowlSurface(course.wash,x,z)+.48,swimming:true,onGround:false,
      yaw:Math.atan2(x,z)*180/Math.PI,...(rcDrive&&{remote:0,rcDrive:true})};
    for(let i=0;i<50;i++) p=move(p,{yaw:p.yaw,pitch:0,fwd,right:0,buttons:0},[],i/60,walls,false,null,14,null,null,course);
    return (p.x-x)*w.ux+(p.z-z)*w.uz;
  };
  assert.ok(swim(90,-1)<0);
  assert.ok(swim(90,0)>0);
  assert.ok(swim(90,1)>swim(90,0));
  assert.equal(swim(90,1,true),swim(90,0));
  assert.ok(swim(172,-1)>0);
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
