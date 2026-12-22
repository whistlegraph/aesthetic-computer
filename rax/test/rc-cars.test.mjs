import {test} from 'node:test';
import assert from 'node:assert/strict';
import {CFG} from '../world.mjs';
import {voyage,SEA_PERIOD,deckWaterLevel} from '../bowl-ship.mjs';
import {WALK} from '../bowl-walk.mjs';
import {RAXBOWLPOLE} from '../raxbowlpole.mjs';
import {makeRCView} from '../rc-view.mjs';
import {RemoteRace,RC_GATES,driveCar,nearbyRemote,packCar,unpackCar,rcBed,rcSurface,crossGate} from '../rc-cars.mjs';
const epoch=Date.UTC(2026,11,13)/1000;
const sea=t=>voyage(epoch+t,true);
const course=sea(90);
function driver() {
  const race=new RemoteRace(course), c=race.cars[0];
  const p={seat:0,x:c.rx,z:c.rz,y:c.y+.4,alive:true,yaw:0};
  const visit={player:p};
  return {race,c,p,visit};
}
test('one shared car and remote can only be claimed by one player at a time',()=>{
  const {race,c,p,visit}=driver();
  assert.equal(race.snapshot().cars.length,1);
  assert.equal(nearbyRemote(race.cars,p,course),c);
  for(const bad of [{x:35},{pole:{}},{skyEntry:true},{alive:false},{remote:0},{y:44},{seaTicks:1},
      {bike:true},{boat:true},{frozen:true},{bell:true},{balloon:true},{obbyGrip:true}]){
    assert.equal(nearbyRemote(race.cars,{...p,...bad},course),undefined);
  }
  const other={player:{...p,seat:1}};
  assert.equal(race.control(visit,'take',3,course),false);
  assert.ok(race.control(visit,'take',0,course));
  assert.equal(race.control(other,'take',0,course),false);
  assert.equal(race.control(other,'drive',0,course),false);
  assert.equal(race.control(other,'take',1,course),false);
  assert.equal(nearbyRemote(race.cars,other.player,course),undefined);
  assert.ok(race.control(visit,'drop',0,course));
  assert.ok(race.control(other,'take',0,course));
  assert.equal(c.owner,1);
  assert.ok(race.control(other,'drop',0,course));
  Object.assign(p,{x:c.rx,z:c.rz});
  assert.ok(race.control(visit,'take',0,course));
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
test('wheels follow the dry bank in both directions at surface speed',()=>{
  const {c}=driver();
  for (const sign of [-1,1]) {
    Object.assign(c,{x:13.25,y:rcBed(13.25,0),z:0,yaw:sign*Math.PI/2,vx:sign*17,vz:0});
    const {x,y,z}=c;
    driveCar(c,{fwd:1},course);
    assert.equal(c.air,false);
    assert.equal(c.y,rcBed(c.x,c.z));
    assert.ok(sign*(c.y-y)>.15);
    const travel=Math.hypot(c.x-x,c.y-y,c.z-z);
    assert.ok(Math.abs(travel-Math.hypot(c.vx,c.vz)/60)<.002);
  }
});

test('the chassis and both axles lean together on an uphill and a traverse',()=>{
  const {race,c}=driver();
  const view=makeRCView();
  Object.assign(c,{x:13,z:0,y:rcBed(13,0)});
  for (const yaw of [Math.PI/2,0]) {
    c.yaw=yaw;
    const shown=view.prepare(race,course,{},1000*(2-yaw),false);
    const poses=[];
    view.drawFleet((mesh,x,y,z,a,pitch,scale,roll)=>poses.push({x,y,z,pitch,roll}),
      shown,course,[],0,-1,false,false);
    const [body,rear,front]=poses;
    assert.ok(yaw ? body.pitch< -1 && front.y>rear.y : body.roll>1);
    for (const axle of [rear,front]) {
      assert.equal(axle.pitch,body.pitch);
      assert.equal(axle.roll,body.roll);
    }
    assert.ok(Math.abs(Math.hypot(front.x-rear.x,front.y-rear.y,front.z-rear.z)-.686)<1e-6);
  }
});

test('a fast approach launches, carries around the lip and lands facing downhill on both peers',()=>{
  const {c,visit,race}=driver();
  assert.ok(race.control(visit,'take',0,course));
  Object.assign(c,{x:0,z:-6,y:0,yaw:Math.PI-.28,vz:-15,vx:4});
  for (let i=0;i<90 && !c.air;i++) driveCar(c,{fwd:1},course);
  assert.ok(c.pipe && c.vy>5);
  const {x,z,pipe:{r}}=c;
  const predicted=unpackCar(packCar(c),c.id);
  let top=c.y;
  for (let i=0;i<150 && c.air;i++) {
    driveCar(c,{fwd:1},course);
    driveCar(predicted,{fwd:1},course);
    assert.ok(Math.abs(Math.hypot(c.x,c.z)-r)<1e-6);
    assert.ok(Math.hypot(predicted.x-c.x,predicted.y-c.y,predicted.z-c.z)<.04);
    top=Math.max(top,c.y);
  }
  assert.ok(top>WALK.y+1 && Math.hypot(c.x-x,c.z-z)>1);
  assert.equal(c.air,false);
  assert.equal(c.pipe,undefined);
  assert.ok(c.x*c.vx+c.z*c.vz<0 && c.x*Math.sin(c.yaw)+c.z*Math.cos(c.yaw)<0);
  for(let i=0;i<30;i++) driveCar(c,{fwd:1},course);
  assert.ok(Math.hypot(c.x,c.z)<10.3 && !c.air);
});

test('a bank jump carries climbing speed and releases cleanly even if the driver drops the remote',()=>{
  const {c,visit,race}=driver();
  assert.ok(race.control(visit,'take',0,course));
  Object.assign(c,{x:12,z:0,y:rcBed(12,0),yaw:Math.PI/2,vx:12,vz:0});
  driveCar(c,{fwd:1,jumpPressed:true},course);
  assert.ok(c.air && c.pipe && c.vy>10);
  assert.ok(race.control(visit,'drop',0,course));
  const copy=unpackCar(race.snapshot().cars[0],0);
  assert.ok(copy.pipe && copy.owner===-1 && copy.next===-1 && !copy.laps && !copy.start);
  for(let i=0;i<160 && copy.air;i++) driveCar(copy,null,course);
  assert.ok(!copy.air && !copy.pipe && copy.vx<0);
});

test('each arch faces the timed crossing and spans the track',()=>{
  RC_GATES.forEach(({x,z,yaw,ux,uz},i)=>{
    // Walk through the model along local -Z, towards the next gate.
    const dx=-Math.sin(yaw), dz=-Math.cos(yaw);
    assert.ok(Math.abs(dx+uz)<1e-6 && Math.abs(dz-ux)<1e-6);
    const car={x:x+dx,z:z+dz,next:-1};
    crossGate(car,x-dx,z-dz,60);
    assert.equal(car.next,(i+1)%RC_GATES.length);
  });
});
test('both gate feet stay on the surface and the crossbar meets both posts',()=>{
  const view=makeRCView(), g=RC_GATES[0];
  for (const now of [voyage(epoch+90),voyage(epoch+20),sea(90)]) {
    const calls=[];
    view.drawFleet((mesh,x,y,z,yaw,pitch,scale,roll)=>calls.push({x,y,z,yaw,scale,roll}),
      {cars:[],mine:{next:0}},now,[],0,0,false,true);
    const [outer,inner,bar,arrows]=calls;
    const half=g.width/2*bar.scale;
    assert.equal(arrows.yaw,g.yaw);
    for (const [p,sign] of [[outer,-1],[inner,1]]) {
      assert.equal(p.y,rcSurface(now,p.x,p.z));
      const run=sign*half*Math.cos(bar.roll);
      assert.ok(Math.abs(bar.x+run*Math.cos(bar.yaw)-p.x)<1e-6);
      assert.ok(Math.abs(bar.z-run*Math.sin(bar.yaw)-p.z)<1e-6);
      assert.ok(Math.abs(bar.y+sign*half*Math.sin(bar.roll)-(p.y+1.82))<1e-6);
    }
  }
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
test('the open car crosses the empty centre, floats through a breaker and lands on the dry deck',()=>{
  const open=t=>voyage(epoch+t), c=new RemoteRace(open(0)).cars[0];
  Object.assign(c,{x:0,z:-.74,vx:0,vz:15,yaw:0,y:rcBed(0,-.74)});
  let crossed=false, floated=false, landed=false;
  for(let i=1;i<=SEA_PERIOD*60;i++){
    const now=open(i/60);
    driveCar(c,{fwd:1,right:i<10?0:Math.sin(i/90),buttons:2,jumpPressed:i%76===0},now);
    const r=Math.hypot(c.x,c.z), bed=rcBed(c.x,c.z), water=deckWaterLevel(now,c.x,c.z);
    assert.ok(r<=WALK.railAt-.45 && Number.isFinite(c.y));
    assert.ok(c.y>=Math.max(bed,water)-.001);
    if (i<10 && r<.3) crossed=true;
    if (water>bed+.2 && c.wet && Math.abs(c.y-water)<.001) floated=true;
    if (floated && !Number.isFinite(water) && !c.wet && c.y===bed) landed=true;
  }
  assert.ok(crossed && floated && landed);
});
test('an unowned car cannot be driven by a second command or by stale inputs',()=>{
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
