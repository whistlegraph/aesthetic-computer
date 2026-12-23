import {test} from 'node:test';
import assert from 'node:assert/strict';
import {CFG,HZ,spawn,move,slabOf,STAGE_HALF} from '../world.mjs';
import {bowlMovement,command,reconcile,interpolate} from '../net.mjs';
import {WALK,walkBoxes} from '../bowl-walk.mjs';
import {voyage,bowlSurface,tide} from '../bowl-ship.mjs';
import {bowlHeight} from '../skate-bowl.mjs';
import {HIGH_BAR as bar,highBarWalls,canReachBar,swingPower} from '../high-bar.mjs';
import {highBarPose,highBarCamera,barHand,barLeg,barFlow,barSpine,barLookYaw,createHighBar,highBarHint,highBarLabel,swingCue,barHud} from '../high-bar-view.mjs';
import {headOnNeck,turnedPoint,LEG} from '../gait.mjs';
import {SPINE,newSpine,bend} from '../spine.mjs';
import {backflipPose,headUp,turnView} from '../trick-hud.mjs';
import {Projector,LOOK_FOV} from '../project.mjs';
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
const dot=(a,b)=>a[0]*b[0]+a[1]*b[1]+a[2]*b[2];
const lens=new Projector({});
function eyes(p,aspect=16/9,lastGrip) {
  const {eye,aim,turn,widen,hold}=highBarCamera(p,CFG.eyeHeight,aspect,lastGrip);
  lens.camera(eye,aim,aspect,0,LOOK_FOV+widen);
  const {forward,right,up,sx,sy}=lens;
  return {eye,forward,right,up,sx,sy,hold,...turnView(turn,eye,lens)};
}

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
function pump(direction=1,yaw=0,z=bar.z) {
  let p=catchBar({yaw,z}), fwd=direction;
  const swings=[],frames=[p];
  for (let i=0;i<10*HZ && p.highBar.giants<3;i++) {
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
  const reach=step(body(),jump);
  const {eye}=eyes(reach);
  near(eye.x,reach.x);
  assert.ok(Math.hypot(eye.y-reach.y,eye.z-reach.z)<.05);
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

test('jumping into reach catches from either side without another press',()=>{
  for (const course of [wet,dry]) for (const dir of [-1,1]) {
    const z=bar.z+(dir<0 ? 1.6 : -1.45);
    const y=(dir<0 ? WALK.y : bowlHeight(0,z,STAGE_HALF))+CFG.eyeHeight;
    const start=body({z,y,vz:dir*6,yaw:dir<0?180:0});
    assert.ok(!canReachBar(start));
    let p=step(start,{...jump,fwd:1},walls,course);
    assert.ok(p.barJump && !p.barReach && !highBarCamera(p,CFG.eyeHeight));
    for(let i=0;i<30 && !p.highBar;i++) p=step(p,{fwd:1},walls,course);
    assert.ok(p.highBar && !p.barJump && !p.barReach && !p.onGround);
    assert.equal(p.highBar.facing,dir);
    let walk=start;
    for(let i=0;i<30;i++) walk=step(walk,{fwd:1},walls,course);
    assert.ok(!walk.barJump && !walk.highBar);
  }
  const start=body({z:bar.z+1.6,yaw:180});
  const air=step(start,jump);
  for(const c of [{buttons:2},{barDrop:true},{rag:true}]) assert.ok(!step(air,c).barJump);
  assert.ok(!step(air,{},floor).barJump);
  let miss=air;
  for(let i=0;i<2*HZ;i++) miss=step(miss);
  assert.ok(!miss.barJump && !miss.highBar && !miss.barReach);
});

test('a standing start catches on the rise or descent without a second jump',()=>{
  for (const ticks of [0,1,2]) for (const gap of [1.45,1.55,1.65,1.75]) {
    let p=body({z:bar.z+gap,yaw:180});
    for (let i=0;i<ticks;i++) p=step(p,{fwd:1});
    assert.ok(!canReachBar(p));
    p=step(p,{...jump,fwd:1});
    let falling=false;
    for (let i=0;i<45 && !p.highBar;i++) {
      falling ||= p.vy<0;
      p=step(p,{fwd:1});
    }
    assert.ok(p.highBar && !p.barJump && !p.barReach);
    if (!ticks && gap>=1.65) assert.ok(falling);
  }
});

test('jumping off a skateboard frees both hands, a ride command alone cannot grab the rail',()=>{
  const rider=body({bike:true,monowheel:{type:'skateboard',speed:0,lean:0,roll:0}});
  let p=step(rider,{...jump,bike:true});
  assert.ok(!p.bike && !p.monowheel && p.barReach);
  for (let i=0;i<25 && !p.highBar;i++) p=step(p);
  assert.ok(p.highBar);
  for (const other of [step(rider,{bike:true}),step(body(),{...jump,bike:true})])
    assert.ok(!other.highBar && !other.barReach && !other.barJump);
});

test('a new tap after Drop survives the landing on the moving bank, holding Jump does not re-grab',()=>{
  function retry(age,angle,offset,hold=false) {
    let tick=0;
    const start=age-tide(0).age;
    const advance=(p,c)=>step(p,c,walls,voyage(start+tick++/HZ,true));
    const swing=advance(body({x:.6,highBar:{angle,speed:-2,facing:1,tap:0,arc:0,giants:0,tuck:0}}));
    const held=hold ? {buttons:1,jumpPressed:false} : {};
    let p=advance(swing,{barDrop:true,...(hold && jump)});
    for (let i=0;i<bar.cooldown+offset;i++) p=advance(p,held);
    assert.ok(!p.highBar);
    if (!offset) assert.ok(canReachBar(p));
    p=advance(p,hold ? held : jump);
    for(let i=0;i<HZ && !p.highBar;i++) p=advance(p,held);
    return p;
  }
  for (const age of [31,40,47,51,91]) for (const offset of [-1,0,2]) {
    const p=retry(age,-.55,offset);
    assert.ok(p.highBar && !p.barJump && !p.barReach);
  }
  const outside=retry(47,-.7,0);
  assert.ok(!outside.highBar && outside.z<bar.z-bar.reach);
  assert.ok(!retry(47,-.55,0,true).highBar);
});

test('a shimmy moves one hand at a time, keeps a grip and stops inside each post',()=>{
  for(const yaw of [0,180]) for(const right of [-1,1]) {
    let p=catchBar({yaw});
    const facing=p.highBar.facing, sign=-right*facing;
    for(let n=1;n<=bar.strideTicks;n++){
      p=step(p,{right:n===1 ? right : 0,yaw:yaw+70});
      const plant=n<=bar.strideTicks/2 ? -right : right;
      const hand=barHand(p,plant);
      near(hand.lift,0);
      near(p.x+hand.shift,plant===right ? sign*bar.stride : 0);
      if(n===bar.strideTicks/4 || n===3*bar.strideTicks/4) near(barHand(p,-plant).lift,1);
      near(eyes(p).eye.x,eyes({...p,x:0}).eye.x+p.x);
    }
    near(p.x,sign*bar.stride);
    assert.ok(!p.highBar.shimmy);
    for(const direction of [right,-right]){
      for(let n=0;n<5*HZ;n++){
        p=step(p,{right:direction});
        assert.ok(Math.abs(p.x)<=bar.grip);
        for(const side of [1,-1]) {
          const x=p.x-facing*side*.27+barHand(p,side).shift;
          assert.ok(Math.abs(x)<bar.half-bar.post-.12);
        }
      }
      near(p.x,-direction*facing*bar.grip);
      near(p.vx,0);
      near(swingPower(p.highBar),0);
    }
  }
});

test('a held tuck folds both legs, preserves their lengths and cannot pump from rest',()=>{
  let p=catchBar();
  const rest=eyes(p);
  for(const buttons of [2,0,2,0]) {
    for(let n=0;n<bar.tuckTicks;n++) {
      p=step(p,{buttons});
      near(swingPower(p.highBar),0);
      assert.deepEqual(eyes(p).eye,rest.eye);
      for(const side of [-1,1]) {
        const hip=[side*.125,.74,0];
        const {knee,ankle}=barLeg(p,hip,side,{x:-1,z:0},{x:0,z:1});
        const distance=(a,b)=>Math.hypot(...a.map((v,i)=>v-b[i]));
        near(distance(hip,knee),LEG[0]); near(distance(knee,ankle),LEG[1]);
        if(n===bar.tuckTicks-1) {
          if(buttons) assert.ok(knee[1]>.95 && knee[2]>.23 && ankle[2]<knee[2]);
          else assert.ok(ankle[1]<.01 && knee[1]<.4);
        }
      }
    }
    near(p.highBar.tuck,buttons ? 1 : 0);
  }
});

test('a tuck turns faster through a giant and opens smoothly when jumping out of a shimmy',()=>{
  for(const dir of [1,-1]){
    const {frames,fwd}=pump(dir);
    let tucked=frames.find(p=>p.highBar.giants===1), straight=tucked;
    while(straight.highBar.giants<2) straight=step(straight,{fwd});
    let n=0;
    while(tucked.highBar.giants<2 && n++<2*HZ) tucked=step(tucked,{fwd,buttons:2});
    assert.ok(n<.9*HZ && tucked.highBar.giants===straight.highBar.giants);
    for(let i=0;i<4;i++) tucked=step(tucked,{fwd,right:dir,buttons:2});
    const flight=step(tucked,{...jump,buttons:3});
    assert.ok(flight.flipOpen?.bar && !flight.highBar);
    near(flight.vx,tucked.vx);
    const leg=p=>barLeg(p,[0,.74,0],1,{x:-1,z:0},{x:0,z:1});
    for (const joint of ['knee','ankle']) for (let i=0;i<3;i++) near(leg(flight)[joint][i],leg(tucked)[joint][i]);
    for(const side of [-1,1]) near(barHand(tucked,side).shift,barHand(flight,side).shift);
    assert.ok(leg({...flight,footFrames:flight.flipTicks}).ankle[1]<.01);
  }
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
    assert.ok(fwd ? peak>.3 && peak<.42 : peak===0);
    const power=swingPower(p.highBar);
    for (let i=0;i<4*HZ;i++) p=step(p);
    assert.ok(swingPower(p.highBar)<=power);
  }
});

test('a moving catch saves pumps, and switching too early wastes them',()=>{
  const {swings,p}=pump(1,0,bar.z+.5);
  assert.ok(swings.length>0 && swings.length<6);
  assert.equal(p.highBar.giants,3);
  let early=catchBar();
  for (let i=0;i<6*HZ;i++) {
    early=step(early,{fwd:Math.floor(2*i/HZ)%2 ? -1 : 1});
    assert.ok(swingPower(early.highBar)<.15);
  }
});

test('six reversals from a dead hang build into continuous giants in either direction',()=>{
  for (const yaw of [0,180]) for (const dir of [-1,1]) {
    const {p,frames,swings,fwd}=pump(dir,yaw);
    assert.equal(swings.length,6);
    assert.ok(swings.every((angle,i)=>!i || angle>swings[i-1]));
    const gold=frames.findIndex(q=>swingPower(q.highBar)===1);
    assert.ok(gold>5*HZ && gold<6*HZ);
    assert.equal(p.highBar.giants,3);
    const lap=frames.length-1-frames.findIndex(q=>q.highBar.giants===2);
    assert.ok(lap>.9*HZ && lap<1.05*HZ);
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

test('the eye turns through handstand with both hands on the rail in landscape and portrait',()=>{
  for (const yaw of [0,180]) for (const dir of [-1,1]) {
    const {frames}=pump(dir,yaw);
    let inverted=false;
    for (let i=0;i+3<frames.length;i+=3) {
      const history=[{tick:i,players:[frames[i]]},{tick:i+3,players:[frames[i+3]]}];
      const p=interpolate(history,i+1.6,0), q=highBarPose(p,CFG.eyeHeight);
      const base=q.y-CFG.eyeHeight, pose=backflipPose(q,base);
      for (const aspect of [16/9,390/844]) {
        const {eye,forward,right,up,sx,sy}=eyes(p,aspect);
        near(eye.x,q.x);
        assert.ok(Math.hypot(eye.y-bar.y,eye.z-bar.z)<.5);
        if (up[1]<-.95 && eye.y>bar.y) inverted=true;
        for (const side of [-1,1]) {
          const [x,y,z]=pose(q.x+side*.27,base+.9+bar.length,q.z);
          near(x,q.x+side*.27); near(y,bar.y); near(z,bar.z);
          const ray=[x-eye.x,y-eye.y,z-eye.z],depth=dot(ray,forward);
          assert.ok(depth>.3);
          const across=dot(ray,right)*sx/depth, above=dot(ray,up)*sy/depth;
          assert.ok(Math.abs(across)<.8 && across*side*q.highBar.facing<0);
          assert.ok(above>0 && above<.8);
        }
      }
    }
    assert.ok(inverted);
  }
});

test('the camera follows the face around the neck and clears both raised arms',()=>{
  for (const yaw of [0,180]) {
    const {frames}=pump(1,yaw);
    const facing=frames[0].highBar.facing;
    for (const side of [-1,1]) {
      near(barLookYaw(yaw+side*132,facing),(yaw+side*90+360)%360);
      near(barLookYaw(yaw+side*89,facing),(yaw+side*89+360)%360);
    }
    for (const frame of [frames[0],frames.find(p=>Math.abs(p.highBar.angle)>3.1)]) {
      const body=highBarPose(frame,CFG.eyeHeight),base=body.y-CFG.eyeHeight;
      const trunk={yaw:yaw*Math.PI/180,lean:0,tilt:0};
      const turn=backflipPose(body,base);
      for (const offset of [-90,-40,0,40,90]) for (const pitch of [-85,-60,-35,-10,0,45,85]) {
        const p={...frame,yaw:yaw+offset,pitch};
        const {headYaw,lean,eye}=highBarCamera(p,CFG.eyeHeight);
        const origin=headOnNeck(body.x,base,body.z,trunk,{yaw:headYaw,lean,tilt:0});
        // Centre of the two eye rectangles in avatarFace.
        const face=turnedPoint([0,1.625,.19],headYaw,lean).map((x,i)=>x+origin[i]);
        const expected=turn(...face);
        for (const aspect of [16/9,390/844]) {
          const actual=eyes(p,aspect).eye;
          near(actual.x,expected[0]); near(actual.y,expected[1]); near(actual.z,expected[2]);
        }
        for (const side of [-1,1]) assert.ok(Math.hypot(eye.x-body.x+side*.27,eye.z-body.z)>.13);
        if (pitch===-85) assert.ok((eye.z-body.z)*facing>.15,'look down in front of the chest');
      }
    }
  }
});

test('looking along the rail leaves the swing alone, and a drop eases out of handstand',()=>{
  const {frames}=pump();
  const top=frames.find(p=>Math.abs(p.highBar.angle)>3.1);
  const ahead=eyes(top), side=eyes({...top,yaw:90,pitch:-10});
  // Compare with the hanging view so the upward look at the rail cancels out.
  assert.ok(side.forward[0]>.9 && dot(ahead.up,eyes(frames[0]).up)<-.999);
  assert.notDeepEqual(side.eye,ahead.eye);
  assert.deepEqual(ahead.hold,side.hold);
  let p=step(top,{barDrop:true}), prev=ahead;
  for (let i=0;i<bar.cooldown;i++) {
    const next=eyes(p,16/9,prev.hold);
    if (!i) near(dot(ahead.up,next.up),1);
    assert.ok(dot(prev.up,next.up)>.94);
    prev=next;
    p=step(p);
  }
  assert.ok(prev.up[1]>.999);
  assert.equal(highBarCamera(p,CFG.eyeHeight,16/9,prev.hold),null);
});

test('Drop lets go, an early release is small, a powered release carries the tangent into a layout',()=>{
  const rest=catchBar();
  const early=step(rest,jump);
  assert.ok(!early.highBar && !early.footTrick && early.vy>0 && early.vy<CFG.jumpVelocity);
  for (const yaw of [0,180]) for (const dir of [-1,1]) {
    const {frames,fwd}=pump(dir,yaw);
    const rise=frames.find(p=>p.highBar.giants>=2 && p.highBar.angle*fwd>.77 && p.highBar.angle*fwd<1);
    const c=bowlMovement(command({seq:50,yaw,pitch:0,fwd:0,right:0,barDrop:true}));
    assert.ok(c.barDrop && !c.drop);
    const drop=step(rise,c);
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
    const before=eyes(rise), after=eyes(release);
    for (const axis of ['x','y','z']) near(before.eye[axis],after.eye[axis]);
    for (const axis of ['forward','up','right']) near(dot(before[axis],after[axis]),1);
    const end=eyes({...release,footFrames:release.flipTicks});
    for (const axis of ['x','y','z']) near(end.eye[axis],release[axis]);
    near(end.forward[2],rise.highBar.facing);
    near(end.up[1],1);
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
  const commands=[],frames=[p],release=8*HZ;
  for (let seq=1;seq<=release+1;seq++) {
    if (p.highBar?.speed*fwd<0) fwd=-fwd;
    const cmd=command({seq,fwd:p.highBar ? fwd : 0,right:seq>40 && seq<90 ? 1 : 0,
      buttons:seq>=144 && seq<=176 ? 2 : 0,yaw:0,pitch:0,
      ...(seq===1 || seq===release ? jump : {}),highBar:{giants:99}});
    assert.equal(cmd.highBar,undefined);
    commands.push(cmd);
    p=step(p,cmd);
    frames.push(p);
  }
  assert.ok(frames[release-1].highBar.giants>=2 && p.flipOpen.bar);
  for (const ack of [1,2,3,30,90,180,250,330,380,release-1,release]) {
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
  assert.match(highBarHint(body(),'keys'),/SPACE.*CATCH/);
  assert.match(highBarHint(rest,'keys'),/W.*S.*RELEASE/);
  assert.match(highBarHint(p,'keys'),fwd>0 ? /HOLD W/ : /HOLD S/);
  assert.match(highBarHint(p,'pad'),/A RELEASE/);
  assert.match(highBarHint(p,'touch'),/JUMP RELEASE/);
  assert.match(highBarLabel(body(),'keys'),/SPACE to catch/);
  assert.match(highBarLabel(rest,'pad'),/left stick.*Shimmy.*B to tuck.*A to release.*X to drop/);
  assert.match(highBarLabel(rest,'keys'),/A and D.*Shift to tuck.*SPACE to release/);
  assert.match(highBarLabel(p,'touch'),/Hold (UP|DOWN).*JUMP to release/);
  for (const [input,w,h] of [['keys',960,540],['touch',390,844],['pad',640,360]]) {
    const mesh=barHud(model,p,input,w,h,3);
    assert.ok(mesh.length && mesh.every(Number.isFinite));
    for (let i=0;i<mesh.length;i+=6) {
      assert.ok(Math.abs(mesh[i])<w/2 && Math.abs(mesh[i+1])<h/2);
    }
  }
  const buttons=playButtons({body:true,build:true,highBar:true});
  assert.deepEqual(buttons.map(b=>b.name),['jump','duck','drop','talk']);
  assert.deepEqual(buttons.slice(0,3).map(b=>b.code),['Space','ShiftLeft','KeyX']);
  assert.ok(!playButtons({body:true,barLayout:true}).some(b=>b.name==='drop'));
});

// 🤸 The body on the bar as a chain (high-bar-view.mjs barFlow).
const grip=(angle,speed=0,more)=>({highBar:{angle,speed,tap:0,tuck:0,facing:1,...more}});
const level=Math.sqrt(2*28/1.5); // (the speed under the rail of a swing that tops out level with it)

test('every joint of the swinging body stays in its range, with no gaps in the numbers',()=>{
  for (let angle=-Math.PI;angle<=Math.PI;angle+=Math.PI/12)
    for (let speed=-10;speed<=10;speed+=1.25)
      for (const tap of [-1,0,1]) for (const tuck of [0,.5,1]) for (const t of [0,3.7]) {
        const p=grip(angle,speed,{tap,tuck}), flow=barFlow(p,t);
        for (const [key,value] of Object.entries(flow)) assert.ok(Number.isFinite(value),key+' at '+[angle,speed,tap,tuck]);
        const fold=flow.thigh-flow.shin;
        assert.ok(fold>=0 && fold<3.1,'a knee only folds back: '+fold);
        assert.ok(Math.abs(flow.flex)<.5 && Math.abs(flow.wave)<.2 && Math.abs(flow.head)<.45);
        assert.ok(flow.shrug>=0 && flow.shrug<.03);
        const ankle=flow.shoePitch+flow.shin; // (the foot against its shin: 1.1 was the fixed point of the old pose)
        assert.ok(ankle>.6 && ankle<1.5,'the toes stay pointed: '+ankle);
        if (!tuck) assert.ok(Math.abs(flow.thigh)<.95 && fold<.5);
        for (const side of [-1,1]) {
          const hip=[side*.125,.74,0], {knee,ankle}=barLeg(p,hip,side,{x:-1,z:0},{x:0,z:1},flow);
          const distance=(a,b)=>Math.hypot(...a.map((v,i)=>v-b[i]));
          near(distance(hip,knee),LEG[0]); near(distance(knee,ankle),LEG[1]);
        }
      }
});

test('a dead hang is long and loose, and only drifts a little',()=>{
  let low=Infinity, high=-Infinity;
  for (let t=0;t<12;t+=.1) {
    const flow=barFlow(grip(0,0),t);
    assert.ok(Math.abs(flow.thigh)<.09 && Math.abs(flow.flex)<.03 && Math.abs(flow.wave)<.01 && Math.abs(flow.head)<.03);
    const fold=flow.thigh-flow.shin;
    assert.ok(fold>.03 && fold<.12,'soft knees');
    const {ankle}=barLeg(grip(0,0),[0,.74,0],1,{x:-1,z:0},{x:0,z:1},flow);
    assert.ok(ankle[1]<.012 && Math.abs(ankle[2])<.12);
    low=Math.min(low,flow.thigh); high=Math.max(high,flow.thigh);
  }
  assert.ok(high-low>.03,'it is never quite still');
  // The drift is gone by the time there is a swing to read.
  assert.deepEqual(barFlow(grip(.9,0),0),barFlow(grip(.9,0),5));
});

test('a swing one way is the mirror of the same swing the other way',()=>{
  for (const [angle,speed] of [[1.2,0],[.6,3],[0,level],[-.7,4],[2.6,5],[0,-level],[-1.4,-1]])
    for (const tap of [0,.6]) {
      const a=barFlow(grip(angle,speed,{tap})), b=barFlow(grip(-angle,-speed,{tap:-tap}));
      for (const key of ['thigh','flex','wave','head']) near(a[key],-b[key]);
      near(a.shrug,b.shrug);
      // Only the knees and the toes know front from back.
      assert.ok(a.thigh-a.shin>=0 && b.thigh-b.shin>=0);
    }
});

test('the legs are thrown up at each high point and trail through the bottom, from the back down to the toes',()=>{
  const front=barFlow(grip(1.4,0)), back=barFlow(grip(-1.4,0));
  assert.ok(front.thigh>.3 && front.flex>.1,'a hollow float in front');
  assert.ok(front.thigh-front.shin<.01,'with long legs');
  assert.ok(back.thigh< -.3 && back.thigh-back.shin>.2,'the heels drift up behind');
  const forward=barFlow(grip(0,level)), backward=barFlow(grip(0,-level));
  assert.ok(forward.thigh< -.15 && forward.thigh-forward.shin>.1 && forward.flex<0,'an arch through the bottom, heels last');
  assert.ok(backward.thigh>.15 && backward.thigh-backward.shin<.01 && backward.flex>0);
  // Each link is further behind than the one above. Rising in front,
  // the upper back turns from arch to hollow first and the toes last.
  let angle=-1.4, speed=0, was;
  const turned={};
  for (let i=0;i<2*HZ;i++) {
    speed-=28/1.5*Math.sin(angle)/HZ; angle+=speed/HZ;
    const flow=barFlow(grip(angle,speed)), fold=flow.thigh-flow.shin;
    const now={back:flow.flex-flow.wave,loin:flow.flex+flow.wave,knee:fold>.001 ? -1 : 1,toes:1.14-flow.shoePitch-flow.shin};
    for (const key in now) if (was?.[key]<0 && now[key]>=0) turned[key] ??= i;
    was=now;
  }
  assert.ok(turned.back<turned.loin && turned.loin<turned.knee && turned.knee<turned.toes,JSON.stringify(turned));
  assert.ok(turned.toes-turned.back>=6,'about a sixth of a second from the shoulders to the toes');
  // Over the top of a giant the body is long again.
  const top=barFlow(grip(Math.PI,4));
  assert.ok(Math.abs(top.thigh)<.2 && Math.abs(top.flex)<.08);
});

test('the back bows and snakes between a pinned pelvis and a pinned neck',()=>{
  const fl={...newSpine(),breathing:true}, out=[0,0,0];
  const at=y=>{bend(fl,0,y,0,0,0,1,out,0,null,0); return out[2];};
  barSpine(fl,{flex:.3,wave:.1});
  near(at(SPINE.foot),0); near(at(SPINE.top),0);
  assert.ok(at(1.08)< -.03,'a hollow back');
  barSpine(fl,{flex:0,wave:.15});
  near(at(SPINE.foot),0); near(at(SPINE.top),0); near(at((SPINE.foot+SPINE.top)/2),0);
  assert.ok(at(.95)<0 && at(1.21)>0,'the low back one way, the upper back the other');
  barSpine(fl,{flex:0,wave:0});
  for (const y of [.7,.9,1.1,1.3]) near(at(y),0);
});

test('letting go keeps the whip, and a watcher reads the speed between snapshots',()=>{
  const {frames}=pump(1);
  const held=frames.find(p=>p.highBar.giants===1 && Math.abs(p.highBar.angle)<.4);
  const flight=step(held,jump);
  assert.ok(flight.flipOpen?.bar && !flight.highBar);
  near(flight.flipOpen.speed,held.highBar.speed);
  const a=barFlow(held), b=barFlow(flight);
  for (const key of Object.keys(a)) near(a[key],b[key]);
  near(barFlow({...flight,footFrames:flight.flipTicks}).thigh,0);
  const i=frames.indexOf(held), p=frames[i-1], q=held;
  const mid=interpolate([{tick:0,players:[p]},{tick:2,players:[q]}],1,0);
  near(mid.highBar.speed,(p.highBar.speed+q.highBar.speed)/2);
});
