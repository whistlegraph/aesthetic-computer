import {test} from 'node:test';
import assert from 'node:assert/strict';
import {CFG} from '../world.mjs';
import {voyage,SEA_PERIOD} from '../bowl-ship.mjs';
import {WALK} from '../bowl-walk.mjs';
import {RAXBOWLPOLE} from '../raxbowlpole.mjs';
import {RemoteRace,RC_COLORS,RC_GATES,driveCar,nearbyRemote,packCar,unpackCar,rcSurface,crossGate,rcBed} from '../rc-cars.mjs';
const epoch=Date.UTC(2026,11,13)/1000;
const sea=t=>voyage(epoch+t,true);
const course=sea(90);
function driver() {
  const race=new RemoteRace(course), c=race.cars[0];
  const p={seat:0,x:c.rx,z:c.rz,y:c.y+.4,alive:true,yaw:0};
  const visit={player:p};
  return {race,c,p,visit};
}
test('eight distinct car / handset pairs with no competing grip, claimed atomically',()=>{
  const {race,c,p,visit}=driver();
  assert.equal(new Set(RC_COLORS.map(([name])=>name)).size,8);
  assert.equal(new Set(RC_COLORS.map(([,rgb])=>rgb)).size,8);
  assert.equal(nearbyRemote(race.cars,p,course),c);
  for(const bad of [{x:35},{pole:{}},{skyEntry:true},{alive:false},{remote:0},{y:44},{seaTicks:1}]){
    assert.equal(nearbyRemote(race.cars,{...p,...bad},course),undefined);
  }
  const other={player:{...p,seat:1}};
  assert.equal(race.control(visit,'take',3,course),false);
  assert.ok(race.control(visit,'take',0,course));
  assert.equal(race.control(other,'take',0,course),false);
  assert.equal(race.control(other,'drive',0,course),false);
  assert.ok(race.control(visit,'drive',0,course));
  assert.ok(p.rcDrive);
  race.apply(visit,{fwd:1,right:.4,buttons:3,jumpPressed:true},0);
  race.step([visit],1,course);
  assert.ok(c.boost && c.air);
  assert.ok(race.control(visit,'back',0,course));
  assert.equal(p.rcDrive,undefined);
  assert.equal(p.remote,0);
  assert.equal(race.control(visit,'drop',1,course),false);
  p.x=17;
  p.alive=false;
  race.step([visit],2,course);
  assert.equal(p.remote,undefined);
  assert.equal(c.owner,-1);
  assert.ok(Math.hypot(c.rx,c.rz)<WALK.railAt);
});
test('a fast lap must cross six arches and finish in order, never backwards or outside',()=>{
  const {c}=driver();
  const through=(i,sign=1,r=9)=>{
    const {ux,uz}=RC_GATES[i];
    const x=ux*r+uz*sign*.3,z=uz*r-ux*sign*.3;
    c.x=ux*r-uz*sign*.3; c.z=uz*r+ux*sign*.3;
    crossGate(c,x,z,60+i*60);
  };
  through(0,-1); through(2,1,0); through(2,1,13);
  assert.equal(c.next,-1);
  through(0); through(2); through(1,-1); through(1,1,15);
  assert.equal(c.next,1);
  assert.equal(c.laps,0);
  for(let i=1;i<=5;i++) through(i);
  assert.equal(c.next,0);
  assert.equal(c.laps,0);
  const g=RC_GATES[0];
  c.x=g.x-g.uz*.1; c.z=g.z+g.ux*.1;
  crossGate(c,g.x+g.uz*.1,g.z-g.ux*.1,420);
  assert.equal(c.laps,1);assert.equal(c.last,360);assert.equal(c.best,360);
});
test('a held throttle and analog lane corrections complete timed laps through rolling water',()=>{
  const {race,c,visit}=driver(),times=[];
  assert.ok(race.control(visit,'take',0,course));
  assert.ok(race.control(visit,'drive',0,course));
  for(let i=1;i<=1200;i++){
    const aim=Math.atan2(c.x,c.z)-Math.PI/2-.33+.3*(9-Math.hypot(c.x,c.z));
    const turn=Math.atan2(Math.sin(c.yaw-aim),Math.cos(c.yaw-aim));
    race.apply(visit,{fwd:.66,right:Math.max(-1,Math.min(1,2.65*turn))},i);
    race.step([visit],i,sea(90+i/60),(id,ticks)=>{assert.equal(id,0);times.push(ticks);});
  }
  assert.ok(times.length>=2);
  assert.deepEqual(race.snapshot().record,[0,Math.min(...times)]);
  assert.equal(c.best,Math.min(...times));
  const clone=unpackCar(packCar(c),0);
  for(const key of ['x','y','z','vx','vz','vy','yaw','charge']) assert.ok(Math.abs(c[key]-clone[key])<.006);
  assert.equal(clone.best,c.best);
  race.control(visit,'drop',0,course);
  assert.equal(c.next,-1);
  assert.deepEqual(race.snapshot().record,[0,Math.min(...times)]);
  race.release(visit,true);
  assert.equal(race.snapshot().record,undefined);
});
test('a full tide on boost stays inside the glass and above the marble, even diving into the pole',()=>{
  const {c}=driver();
  Object.assign(c,{x:0,z:-.74,vx:0,vz:22,yaw:0});
  for(let i=1;i<=SEA_PERIOD*60;i++){
    const seaNow=sea(i/60);
    driveCar(c,{fwd:1,right:Math.sin(i/90),buttons:2,jumpPressed:i%76===0},seaNow);
    assert.ok(Number.isFinite(c.y) && c.y>=rcSurface(seaNow,c.x,c.z)-.001);
    const r=Math.hypot(c.x,c.z);
    assert.ok(r<=WALK.railAt-.45 && r>=RAXBOWLPOLE.radius+.45);
  }
});
test('unowned cars cannot be driven by a second command or by stale inputs',()=>{
  const {race,c,p,visit}=driver();
  for (const action of ['take','drive']) assert.ok(race.control(visit,action,0,course));
  for (let i=0;i<75;i++) race.apply(visit,{fwd:1,buttons:2},1);
  race.step([visit],1,course);
  assert.ok(c.charge>.98);
  for(let i=2;i<15;i++) race.step([visit],i,course);
  assert.equal(c.boost,false);
  race.step([{player:{...p}}],15,course);
  assert.equal(c.owner,-1);
  assert.equal(c.input,null);
});

test('the handset sounds each gate once, celebrates a lap and falls silent on exit',async()=>{
  const {Sfx}=await import('../sfx.mjs');
  const tones=[], driver={ready:true,voice:(...args)=>tones.push(args)};
  const hear=(car,t)=>Sfx.prototype.rcMotor.call(driver,car,t);
  const c=new RemoteRace(course).cars[0];
  hear(c,0);
  c.next=1;
  hear(c,1);
  hear(c,2);
  assert.equal(tones.length,1);
  c.laps=1;
  c.next=2;
  hear(c,3);
  assert.equal(tones.length,4);
  c.vx=11;
  hear(c,4);
  hear(c,9);
  assert.equal(tones.length,5);
  hear(null,20);
  assert.equal(driver.rcSound,null);
  driver.ready=false;
  hear(c,500);
  assert.equal(tones.length,5);
});
test('a player on the drained court can reach a handset',()=>{
  const course=sea(90), race=new RemoteRace(course), {rx,rz}=race.cars[0];
  assert.equal(course.wash.pool.dry,true);
  assert.equal(nearbyRemote(race.cars,{alive:true,x:rx,z:rz,y:rcBed(rx,rz)+CFG.eyeHeight},course)?.id,0);
});
