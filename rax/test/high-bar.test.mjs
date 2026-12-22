import {test} from 'node:test';
import assert from 'node:assert/strict';
import {CFG,HZ,spawn,move,slabOf,STAGE_HALF} from '../world.mjs';
import {command,reconcile,interpolate} from '../net.mjs';
import {WALK,walkBoxes} from '../bowl-walk.mjs';
import {voyage,bowlSurface,tide} from '../bowl-ship.mjs';
import {bowlHeight} from '../skate-bowl.mjs';
import {HIGH_BAR as bar,highBarWalls,canReachBar,swingPower} from '../high-bar.mjs';
import {highBarPose,highBarCamera,createHighBar,highBarHint,highBarLabel,swingCue,barHud} from '../high-bar-view.mjs';
import {backflipPose,headUp} from '../trick-hud.mjs';
import {model,skinOf} from '../paint.mjs';
import {playButtons} from '../touch.mjs';

const floor=[{...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true},...walkBoxes()];
const walls=highBarWalls(floor);
const dry=voyage(91-tide(0).age);
const wet=voyage(32-tide(0).age,true);
const body=extra=>({...spawn(0),x:0,z:bar.z,y:WALK.y+CFG.eyeHeight,yaw:0,pitch:0,onGround:true,...extra});
const jump={buttons:1,jumpPressed:true};
const step=(p,c={},fixed=walls,course=dry)=>move(p,{seq:1,buttons:0,fwd:0,right:0,yaw:p.yaw,pitch:0,...c},
  [],0,fixed,false,null,STAGE_HALF,null,null,course);
const near=(a,b)=>assert.ok(Math.abs(a-b)<1e-7,a+' != '+b);

function catchBar(extra,course=dry,hold=false) {
  let p=step(body(extra),jump,walls,course);
  assert.ok(p.barReach && !p.highBar);
  for (let i=0;i<26 && !p.highBar;i++)
    p=step(p,hold ? {buttons:1,jumpPressed:false} : {},walls,course);
  assert.ok(p.highBar && !p.swimming && !p.onGround && !p.footTrick);
  return p;
}

// Switch only at the turning points. Once over the top, keep pressing
// in the last direction, including through each following handstand.
function pump(direction=1,yaw=0) {
  let p=catchBar({yaw}), fwd=direction;
  const swings=[],frames=[p];
  for (let i=0;i<8*HZ && p.highBar.giants<3;i++) {
    const g=p.highBar;
    if (g.speed*fwd<0) {
      swings.push(Math.abs(g.angle));
      fwd=-fwd;
    }
    p=step(p,{fwd});
    frames.push(p);
  }
  return {frames,swings,fwd,p};
}

test('a fresh jump catches in reach, with a free pair of hands and the practice bar present',()=>{
  assert.equal(highBarWalls(floor),walls);
  assert.equal(walls.length,floor.length+2);
  for (const extra of [{z:bar.z+1.5},{x:bar.grip+.01},{y:2},{alive:false},{frozen:true},{remote:0},
      {bike:true},{boat:true},{monowheel:{}},{skyEntry:true},{swimming:true,seaTicks:1},{pole:{}},
      {trampoline:{}},{limp:true},{prone:true},{barCooldown:1},{flipOpen:{bar:1}},{raxball:0},{balloon:1},{obbyGrip:{}}])
    assert.equal(canReachBar(body(extra)),false,JSON.stringify(extra));
  for (const c of [{},{buttons:2},{buttons:3},{buttons:1,jumpPressed:false},{...jump,noInput:true}]) {
    const p=step(body(),c);
    assert.ok(!p.highBar && !p.barReach);
  }
  for (const unavailable of [floor,highBarWalls(floor,false)]) {
    const p=step(body(),jump,unavailable);
    assert.ok(p.vy>0 && !p.barReach && !p.highBar);
  }
  const p=catchBar(null,dry,true);
  assert.deepEqual(highBarCamera(step(body(),jump),CFG.eyeHeight),highBarCamera(p,CFG.eyeHeight));
  near(p.y,bar.y+CFG.eyeHeight-.9-bar.length);
  near(p.vy,0);
  assert.ok(step(step(p,{noInput:true}),{buttons:1}).highBar);
  assert.ok(!step(p,{},floor).highBar);
  assert.ok(!step(p,{},highBarWalls(floor,false)).highBar);
});

test('a short tap reaches from the bank, the flooded lip and the walk',()=>{
  const z=bar.z-.7;
  const bank=bowlHeight(0,z,STAGE_HALF)+CFG.eyeHeight;
  for (const water of [dry,wet]) {
    assert.ok(catchBar({z,y:bank},water).highBar.angle<0);
    assert.ok(catchBar({z:bar.z+.6},water).highBar.angle>0);
  }
  const level=bowlSurface(wet.wash,0,z);
  assert.ok(level>3.6);
  const p=catchBar({z,y:level+.48,swimming:true,onGround:false},wet);
  assert.ok(!p.leapt && !p.poolJump);
  const reach=step(body(),jump);
  for (const cmd of [{buttons:2},{drop:true},{rag:true}])
    assert.ok(!step(reach,cmd).barReach);
});

test('the posts stop a runner without blocking the approach between them',()=>{
  for (const x of [-bar.half,0,bar.half]) {
    let p=body({x,z:bar.z+1.45,yaw:180});
    for (let i=0;i<24;i++) p=step(p,{fwd:1});
    if (x) assert.ok(p.z>=bar.z+bar.post+CFG.playerRadius-.002);
    else assert.ok(p.z<bar.z);
    assert.ok(!p.highBar);
  }
});

test('steady input from rest swings a little, and rocking short of handstand never counts',()=>{
  for (const fwd of [-1,0,1]) {
    let p=catchBar(), peak=0;
    for (let i=0;i<12*HZ;i++) {
      p=step(p,{fwd});
      peak=Math.max(peak,Math.abs(p.highBar.angle));
      assert.equal(p.highBar.giants,0);
    }
    assert.ok(fwd ? peak>.45 && peak<.8 : peak===0);
    const power=swingPower(p.highBar);
    for (let i=0;i<4*HZ;i++) p=step(p);
    assert.ok(swingPower(p.highBar)<=power);
  }
});

test('reversals build into continuous giants in either direction, even when facing south',()=>{
  for (const yaw of [0,180]) for (const dir of [-1,1]) {
    const {p,frames,swings,fwd}=pump(dir,yaw);
    assert.ok(swings.length>=2 && swings.length<6);
    assert.ok(swings.every((angle,i)=>!i || angle>swings[i-1]));
    assert.equal(p.highBar.giants,3);
    assert.equal(Math.sign(p.highBar.speed),fwd);
    let turns=0,top=0,bottom=0,prior=frames[0];
    for (const q of frames) {
      const g=q.highBar;
      near(Math.hypot(q.y-CFG.eyeHeight+.9-bar.y,q.z-bar.z),bar.length);
      near((q.y-CFG.eyeHeight+.9-bar.y)*q.vy+(q.z-bar.z)*q.vz,0);
      if (Math.abs(g.angle-prior.highBar.angle)>Math.PI) turns++;
      assert.ok(g.giants<=turns);
      if (g.giants) {
        if (Math.abs(g.angle)>3) top=Math.max(top,Math.abs(g.speed));
        if (Math.abs(g.angle)<.14) bottom=Math.max(bottom,Math.abs(g.speed));
        assert.equal(swingPower(g),1);
      }
      prior=q;
    }
    assert.ok(turns>=3 && bottom>2*top && top>2);
    const turned=step(p,{yaw:yaw+180,fwd});
    assert.equal(turned.highBar.facing,p.highBar.facing);
    let slowed=p;
    for (let i=0;i<2*HZ;i++) slowed=step(slowed,{fwd:-fwd});
    assert.equal(slowed.highBar.giants,0);
  }
});

test('interpolated hands stay on the bar through handstand, and the camera stays level',()=>{
  for (const yaw of [0,180]) {
    const {frames}=pump(1,yaw);
    const camera=highBarCamera(frames[0],CFG.eyeHeight);
    for (let i=0;i+3<frames.length;i+=3) {
      const history=[{tick:i,players:[frames[i]]},{tick:i+3,players:[frames[i+3]]}];
      const q=highBarPose(interpolate(history,i+1.6,0),CFG.eyeHeight);
      const base=q.y-CFG.eyeHeight, pose=backflipPose(q,base);
      for (const side of [-1,1]) {
        const [x,y,z]=pose(q.x+side*.27,base+.9+bar.length,q.z);
        near(x,q.x+side*.27); near(y,bar.y); near(z,bar.z);
      }
      assert.deepEqual(highBarCamera(q,CFG.eyeHeight),camera);
    }
  }
});

test('duck drops, an early release is small, a powered release carries the tangent into a layout',()=>{
  const rest=catchBar();
  const early=step(rest,jump);
  assert.ok(!early.highBar && !early.footTrick && early.vy>0 && early.vy<CFG.jumpVelocity);
  for (const yaw of [0,180]) for (const dir of [-1,1]) {
    const {frames,fwd}=pump(dir,yaw);
    const rise=frames.find(p=>p.highBar.giants>=2 && p.highBar.angle*fwd>.77 && p.highBar.angle*fwd<1);
    const drop=step(rise,{buttons:2});
    assert.ok(!drop.highBar && !drop.footTrick && drop.vy<=0 && drop.barCooldown);
    assert.ok(!step(drop,jump).highBar && !step(drop,jump).barReach);
    const release=step(rise,{...jump,seq:51});
    assert.equal(release.footTrick,fwd===1 ? 'backflip' : 'frontflip');
    assert.ok(release.flipOpen.bar && !release.highBar && release.vy>10);
    assert.equal(Math.sign(release.vz),fwd*rise.highBar.facing);
    near(headUp(rise),headUp(release));
    const a=highBarPose(rise,CFG.eyeHeight), b=highBarPose(release,CFG.eyeHeight);
    const hand=p=>backflipPose(p,p.y-CFG.eyeHeight)(p.x+.27,p.y-CFG.eyeHeight+.9+bar.length,p.z);
    for (let i=0;i<3;i++) near(hand(a)[i],hand(b)[i]);
    assert.deepEqual(highBarCamera(rise,CFG.eyeHeight),highBarCamera(release,CFG.eyeHeight));
    if (release.vz>0) continue;
    for (const sea of [wet,dry]) {
      let p=release, peak=p.y;
      for (let i=0;i<105;i++) { p=step(p,{},walls,sea); peak=Math.max(peak,p.y); }
      assert.ok(peak>bar.y+1 && p.z<bar.z-4 && !p.highBar && !p.flipOpen && !p.barCooldown);
      assert.equal(!!p.swimming,sea===wet);
      assert.equal(p.onGround,sea===dry);
      assert.deepEqual(p.footAward,{name:release.footTrick+' layout',seq:51});
    }
  }
});

test('server corrections replay the same pumps, turn count and release',()=>{
  let p=body(), fwd=1;
  const commands=[],frames=[p];
  for (let seq=1;seq<=312;seq++) {
    if (p.highBar?.speed*fwd<0) fwd=-fwd;
    const cmd=command({seq,fwd:p.highBar ? fwd : 0,right:0,yaw:0,pitch:0,
      ...(seq===1 || seq===311 ? jump : {}),highBar:{giants:99}});
    assert.equal(cmd.highBar,undefined);
    commands.push(cmd);
    p=step(p,cmd);
    frames.push(p);
  }
  assert.ok(frames[310].highBar.giants>=2 && p.flipOpen.bar);
  for (const ack of [1,2,3,30,90,180,250,310,311]) {
    const state=JSON.parse(JSON.stringify(frames[ack]));
    const replay=reconcile(state,commands,ack,[],ack,walls,false,null,STAGE_HALF);
    assert.deepEqual(replay.player,p);
  }
});

test('following the highlighted direction builds giants with time to react',()=>{
  for (const lag of [0,6,12,18]) for (const dir of [-1,1]) {
    let p=catchBar(), fwd=dir;
    const cues=[];
    for (let i=0;i<10*HZ && p.highBar.giants<2;i++) {
      cues.push(swingCue(p.highBar));
      fwd=cues[i-lag] || fwd;
      p=step(p,{fwd});
    }
    assert.equal(p.highBar.giants,2,'lag '+lag);
    assert.equal(fwd,Math.sign(p.highBar.speed));
  }
});

test('predicted swing powers the post lights and input-specific controls',()=>{
  const drawBar=createHighBar(model,5), rest=catchBar();
  const frame=(me,other)=>{
    const seen=[];
    drawBar((mesh,x,y,z)=>seen.push({mesh,x,y,z}),[rest,other],me,0);
    return seen;
  };
  const {p,frames,fwd}=pump(1);
  const still=frame(rest), moving=frame(frames[100]), charged=frame(p);
  assert.equal(still.length,1);
  assert.equal(frame(rest,p).length,1);
  assert.equal(frame(body(),p)[1].mesh,charged[1].mesh);
  assert.equal(still[0].z,bar.z);
  assert.ok(skinOf(still[0].mesh));
  assert.ok(charged[1].mesh.length>moving[1].mesh.length);
  assert.ok(charged.every(({mesh})=>mesh.every(Number.isFinite)));
  assert.equal(frame(step(p,jump)).length,1);
  assert.equal(highBarHint(body({x:4}),'keys'),null);
  assert.match(highBarHint(body(),'keys'),/SPACE.*GRAB/);
  assert.match(highBarHint(rest,'keys'),/W.*S.*RELEASE/);
  assert.match(highBarHint(p,'keys'),fwd>0 ? /HOLD W/ : /HOLD S/);
  assert.match(highBarHint(p,'pad'),/A RELEASE/);
  assert.match(highBarHint(p,'touch'),/JUMP RELEASE/);
  assert.match(highBarLabel(body(),'keys'),/SPACE to catch/);
  assert.match(highBarLabel(rest,'pad'),/left stick.*A to release/);
  assert.match(highBarLabel(p,'touch'),/Hold (UP|DOWN).*JUMP to release/);
  for (const [input,w,h] of [['keys',960,540],['touch',390,844],['pad',640,360]]) {
    const mesh=barHud(model,p,input,w,h,3);
    assert.ok(mesh.length && mesh.every(Number.isFinite));
    for (let i=0;i<mesh.length;i+=6) {
      assert.ok(Math.abs(mesh[i])<w/2 && Math.abs(mesh[i+1])<h/2);
    }
  }
  const buttons=playButtons({body:true,build:true,highBar:true});
  assert.deepEqual(buttons.map(b=>b.name),['jump','duck','talk']);
});
