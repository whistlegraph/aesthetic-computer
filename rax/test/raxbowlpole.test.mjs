import {test} from 'node:test';
import assert from 'node:assert/strict';
import {CFG,HZ,spawn,move,slabOf,STAGE_HALF} from '../world.mjs';
import {model,skinOf} from '../paint.mjs';
import {voyage,bowlSurface,SPENT_AT} from '../bowl-ship.mjs';
import {RAXBOWLPOLE as pole, poleStop, canGrabPole, stepPole, poleCamera, polePose, poleHand, createBowlPole} from '../raxbowlpole.mjs';

const body = extra => ({...spawn(0),x:0,z:-.75,y:CFG.eyeHeight,yaw:0,pitch:0,...extra});
const jump = {buttons:1,jumpPressed:true};
const grab = extra => stepPole(body(extra),jump,CFG);
const step = (p,cmd={}) => stepPole(p,{buttons:0,seq:17,...cmd},CFG);
const near = (a,b) => assert.ok(Math.abs(a-b)<1e-7,a+' != '+b);

test('the shaft catches a swimmer and a boosted car, preserving tangential motion',()=>{
  for(const radius of [CFG.playerRadius,.23]) {
    const r=pole.radius+radius;
    for(let i=0;i<16;i++) {
      const x=Math.sin(i*Math.PI/8),z=Math.cos(i*Math.PI/8);
      const from={x:x*3,z:z*3};
      const to={x:-x*4,z:-z*4,y:4.2,vx:-x*32,vz:-z*32};
      assert.equal(poleStop(from,to,radius),to);
      near(to.x,r*x); near(to.z,r*z);
      near(to.vx,0); near(to.vz,0);
    }
    const slide = {x:.14,z:.1,y:4,vx:4,vz:-8};
    poleStop({x:0,z:r},slide,radius,2.3);
    near(slide.z,r); near(slide.x,.14);
    near(slide.vx,4); near(slide.vz,0);
    const over={x:0,z:0,y:16,vx:0,vz:1};
    poleStop({x:0,z:-1},over,radius,14);
    near(over.z,0);
    poleStop({x:0,z:0},over,radius,11);
    near(over.z,r);
  }
});

test('only a jump in reach can attach to the pole',()=>{
  for(const extra of [{z:-1.15},{y:10},{y:-2},{alive:false},{frozen:true},{bike:true},{skyEntry:true},
      {seaTicks:2},{remote:0},{boat:true},{balloon:true},{poleCooldown:2},{limp:true}]) {
    assert.equal(canGrabPole(body(extra)),false);
    assert.equal(grab(extra),null);
  }
  for(const cmd of [{},{buttons:2},{buttons:3},{buttons:1,jumpPressed:false},{buttons:1,noInput:true}])
    assert.equal(step(body(),cmd),null);
  const swim = body({swimming:true,y:4.2,onGround:false,footTrick:'backflip'});
  const p = stepPole(swim,jump,CFG);
  assert.equal(swim.footTrick,'backflip');
  assert.ok(swim.swimming);
  assert.ok(p.pole && !p.swimming && !p.onGround && !p.footTrick);
  assert.ok(step(step(p,{noInput:true}),{buttons:1}).pole,'held jump survives a missed packet');
});

test('climb, rest and slide between the deck and the sail, then release and cool down',()=>{
  let p=grab({swimming:true,y:4.2});
  for(let i=0;i<3*HZ;i++) p=step(p,{fwd:1});
  near(p.y,pole.high); near(p.vy,0);
  const eye=poleCamera(p);
  assert.ok(eye.eye.y>=p.y && eye.aim.y<p.y);
  assert.equal(poleCamera({...p,pitch:-90}).eye.y,pole.high);
  const pose=polePose(p);
  near(pose.climbYaw,0);
  for(const side of [-1,1]) {
    const [x,y,z]=poleHand(p,side);
    assert.ok(Math.hypot(x,z)>.18 && Math.hypot(x,z)<.22);
    assert.ok(Math.hypot(x+side*.27,y-p.y+.43,z-p.z)<.58);
  }
  for(let i=0;i<2*HZ;i++) p=step(p,{fwd:-1});
  near(p.y,CFG.eyeHeight); near(p.vy,0);
  p=step(p,{buttons:2});
  assert.ok(!p.pole && p.poleCooldown && !p.vy);
  for(let i=0;i<pole.cooldown;i++) {
    assert.equal(step(p,jump),null);
    p=poleStop(p,{...p},CFG.playerRadius);
  }
  assert.ok(!p.poleCooldown && step(p,jump).pole);
});

test('a spin stores tangential speed and one full revolution turns the release into a sideflip',()=>{
  for(const side of [-1,1]) {
    let p=grab();
    for(let i=0;i<80;i++) {
      const before=p;
      const cmd={right:side,fwd:.55};
      p=step(p,cmd);
      assert.deepEqual(step(JSON.parse(JSON.stringify(before)),cmd),p,'a snapshot replays the same motion');
      near(Math.hypot(p.x,p.z),pole.hold);
      if (i===24) assert.ok(!step(p,jump).footTrick,'a partial turn stays a plain jump');
    }
    const launch=step(p,jump);
    assert.equal(launch.footTrick,'sideflip');
    assert.equal(launch.flipSide,side);
    assert.ok(!launch.pole && launch.vy>CFG.jumpVelocity);
    near((p.z*launch.vx-p.x*launch.vz)/pole.hold,p.pole.spin*pole.hold);
    assert.ok(p.x*launch.vx+p.z*launch.vz>0);
    assert.ok(!step(p,{buttons:2}).footTrick,'duck simply lets go');
  }
  let p=grab();
  for(let i=0;i<80;i++) p=step(p,{right:i<40 ? 1:-1});
  assert.ok(!step(p,jump).footTrick,'reversing unwinds the turn');
});

test('the sail stays pinned, folds under way, and holds still at reduced motion',()=>{
  const render=createBowlPole(model,5);
  const time=Date.UTC(2026,11,13)/1000, weather={from:270,wind:6,gust:9};
  function frame(t,reduced=false) {
    const seen=[];
    render((mesh,x,y,z,yaw)=>seen.push({mesh,yaw}),{x:1,z:4},voyage(time+t),time+t,reduced,weather);
    assert.equal(seen.length,2);
    return seen;
  }
  const [mast,flag]=frame(0);
  assert.ok(skinOf(mast.mesh).includes(5));
  assert.ok(mast.mesh.every(Number.isFinite));
  const initial=flag.mesh.slice();
  for(let i=1;i<80;i++) {
    const [shaft,cloth]=frame(i/30);
    assert.equal(shaft.mesh,mast.mesh);
    assert.equal(cloth.mesh.buffer,flag.mesh.buffer);
    assert.ok(cloth.mesh.every(Number.isFinite));
    assert.ok(Number.isFinite(cloth.yaw));
    for(let k=0;k<cloth.mesh.length;k+=6) {
      const y=cloth.mesh[k+1];
      assert.ok(y>pole.high+.15 && y<=pole.height);
      if(Math.abs(initial[k]-.14)<.0001) {
        near(cloth.mesh[k],.14);
        near(y,initial[k+1]);
        near(cloth.mesh[k+2],0);
      }
    }
  }
  assert.notDeepEqual(initial,flag.mesh);
  const still=frame(3,true)[1], copy=still.mesh.slice();
  assert.equal(still.yaw,frame(10,true)[1].yaw);
  assert.deepEqual(copy,frame(90,true)[1].mesh);
});

test('kicking away meets the pool again or lands on the newly exposed court',()=>{
  const walls=[{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true}];
  for (const age of [33,SPENT_AT+7]) {
    const sea=voyage(Date.UTC(2026,11,13)/1000+age,true);
    const level=bowlSurface(sea.wash,0,-.6), wet=Number.isFinite(level);
    let p=grab({swimming:wet,onGround:!wet,y:wet ? level+.48 : CFG.eyeHeight});
    for (let i=0;i<80;i++) p=step(p,{right:1});
    p=stepPole(p,{...jump,seq:90},CFG,sea.wash);
    assert.equal(!!p.leapt,wet);
    let peak=p.y;
    for (let i=0;i<120;i++) {
      p=move(p,{yaw:0,pitch:0,buttons:0},[],i/HZ,walls,false,null,STAGE_HALF,null,null,sea);
      peak=Math.max(peak,p.y);
      assert.ok(Math.hypot(p.x,p.z)>=pole.radius+CFG.playerRadius-.001);
    }
    assert.ok(peak>(wet?level:0)+2);
    assert.equal(!!p.swimming,wet);
    assert.equal(p.onGround,!wet);
    assert.equal(p.footAward?.name,'sideflip');
  }
});

test('the same command grabs in focused movement only, with empty hands',()=>{
  const walls=[{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true}];
  const time=Date.UTC(2026,11,13)/1000+33;
  const ride=(p,cmd={},focused=true) => move(p,{yaw:0,pitch:0,buttons:0,...cmd},[],0,walls,
    false,null,STAGE_HALF,null,null,voyage(time,focused));
  const p=body({onGround:false,swimming:true,y:4.16});
  assert.ok(!ride(p,jump,false).pole);
  assert.ok(!ride({...p,remote:0},jump).pole);
  assert.ok(!ride(p).pole);
  let next=ride(p,jump);
  assert.ok(next.pole);
  for(let i=0;i<96;i++) next=ride(next,{fwd:1,right:-1});
  assert.ok(next.y>8);
  const launch=ride(next,jump);
  assert.ok(!launch.pole && launch.poleCooldown);
  assert.equal(launch.footTrick,'sideflip');
});

test('the trick arc follows the predicted rider, shows a full turn and disappears on release',()=>{
  const render=createBowlPole(model,5);
  const time=Date.UTC(2026,11,13)/1000;
  const snap=grab(), frame=me=>{
    const seen=[];
    render((mesh,x,y)=>seen.push({mesh,y}),{x:1,z:4},voyage(time,true),time,false,null,[snap],me,0);
    return seen;
  };
  let p=snap;
  assert.equal(frame(p).length,2);
  for (let i=0;i<30;i++) p=step(p,{right:1,fwd:1});
  const arc=frame(p)[2];
  assert.ok(arc.y>p.y);
  for (let i=0;i<60;i++) p=step(p,{right:1,fwd:1});
  const charged=frame(p)[2];
  assert.ok(charged.mesh.length>arc.mesh.length);
  assert.ok(charged.mesh.every(Number.isFinite));
  assert.equal(frame(step(p,jump)).length,2);
});
