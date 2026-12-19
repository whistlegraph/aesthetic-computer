import test from 'node:test';
import assert from 'node:assert/strict';
import {mkdtemp,readFile,rm,writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {tmpdir} from 'node:os';
import {CFG} from '../world.mjs';
import {createPanels,painter,panelAxes,panelHit} from '../panel.mjs';
import {bowlHeight} from '../skate-bowl.mjs';
import {paintButtons,paintGlass} from '../no-paint-model.mjs';
import {noPaintDisplay} from '../no-paint-client.mjs';
import {noPaintRoom} from '../no-paint-room.mjs';
import {aimPaintTarget,canReachPad,onPaintPad,paintApproach,paintPadAt,paintPads,paintScreen,
  paintOrder,paintFrame,paintLimit,between,lastFrame,exhibition} from '../no-paint.mjs';

const body=({x,z})=>({x,z,y:CFG.eyeHeight,vy:0,alive:true,life:1,onGround:true});
function setup(dir) {
  const a={},b={},viewer={},clients=new Map([[a,0],[b,1],[viewer,-1]]);
  const sessions=new Map([...clients].map(([ws,seat])=>[ws,{seat,signedIn:true,ready:true}]));
  const match={tick:0,stageScheme:'practice',slab:{ship:true},seats:paintPads.map(p=>({player:body(p)}))};
  const room={clients,sessions,match};
  const packets=[];
  const wall=noPaintRoom(dir,(ws,text)=>packets.push([ws,JSON.parse(text)]));
  const step=(count=1)=>{match.tick+=count;wall.step(room,false)};
  const send=(ws,action,version=wall.state())=>wall.press(room,ws,{action,round:version.round,turn:version.turn});
  return {a,b,viewer,match,room,wall,step,send,packets};
}
test('one focusable screen maps both buttons to their jump positions from either approach',()=>{
  assert.equal(paintScreen.label,'No Paint');
  assert.equal(paintScreen.w/paintScreen.cols,paintScreen.h/paintScreen.rows);
  for(const [i,pad] of paintPads.entries()) {
    const target=body(pad);
    assert.ok(onPaintPad(pad,pad.x,pad.z));
    assert.ok(!onPaintPad(paintPads[1-i],pad.x,pad.z));
    assert.ok(!onPaintPad(pad,0,0));
    for (const phone of [true,false]) for (const seat of [0,1]) {
      const eye=body(paintApproach(seat,phone));
      const d=[target.x-eye.x,pad.y-eye.y,target.z-eye.z],r=Math.hypot(...d);
      const ray={x:d[0]/r,y:d[1]/r,z:d[2]/r};
      assert.equal(aimPaintTarget(eye,ray),pad);
      const {x,y}=panelHit(paintScreen,eye,ray);
      assert.ok(Math.abs(x-pad.box.x-pad.box.w/2)<1e-6);
      assert.ok(Math.abs(y-pad.box.y-pad.box.h/2)<1e-6);
      assert.equal(paintPadAt(x,y),pad);
      assert.ok(canReachPad(eye,pad));
      assert.equal(aimPaintTarget(eye,{x:0,y:1,z:0}),undefined);
    }
  }
});
test('the entire glass clears the bank and the picture and divider never vote',()=>{
  const points=[];
  paintGlass((a,b,c)=>points.push(a,b,c),'wall');
  const {across,up}=panelAxes(paintScreen);
  assert.equal(points.length,6);
  for (const [x,y,z] of points) {
    assert.ok(y>bowlHeight(x,z,14),'glass clears the bank');
    const delta=[x-paintScreen.x,y-paintScreen.y,z-paintScreen.z];
    const extent=axis=>Math.abs(axis.reduce((n,k,i)=>n+k*delta[i],0));
    assert.ok(Math.abs(extent(across)-paintScreen.w/2)<1e-6);
    assert.ok(Math.abs(extent(up)-paintScreen.h/2)<1e-6);
  }
  for (const [i,pad] of paintPads.entries()) {
    const eye=body(paintApproach(i));
    function ray(x,y,z) {
      const d=Math.hypot(x-eye.x,y-eye.y,z-eye.z);
      return {x:(x-eye.x)/d,y:(y-eye.y)/d,z:(z-eye.z)/d};
    }
    assert.equal(aimPaintTarget(eye,ray(paintScreen.x,paintScreen.y,paintScreen.z)),paintScreen);
    assert.equal(aimPaintTarget(eye,ray(pad.x*.81,.1,pad.z*.81)),undefined);
    assert.equal(aimPaintTarget(eye,ray((paintPads[0].x+paintPads[1].x)/2,pad.y,
      (paintPads[0].z+paintPads[1].z)/2)),paintScreen);
  }
});
test('local focus, a shared press and the exhibition only repaint the bottom strip',()=>{
  const {cols,rows}=paintScreen, g=painter(cols,rows);
  const art=g.screen.pixels.subarray(0,cols*cols*4);
  const bar=g.screen.pixels.subarray(art.length);
  paintButtons(g);
  const normal=bar.slice();
  paintButtons(g,'no');
  assert.notDeepEqual(bar,normal);
  paintButtons(g,undefined,'paint');
  assert.notDeepEqual(bar,normal);
  paintButtons(g,undefined,undefined,true);
  const closed=bar.slice();
  paintButtons(g,'paint','no',true);
  assert.deepEqual(bar,closed);
  assert.ok(art.every(v=>v===255));
  for (const [x,y] of [[64,64],[0,127],[63,144],[64,158],[128,144],[60,160],[-1,150]])
    assert.equal(paintPadAt(x,y),undefined);
});
test('choice sounds wait for audio, play once at the pad and expire without a replay',()=>{
  const notes=[], mix={ready:false,protected:Promise.resolve(),voice:(...args)=>notes.push(args)};
  const wall=noPaintDisplay({panels:createPanels(),sound:()=>mix});
  wall.panel.previewHz=0; // No cartridge needed to hear a nearby player.
  const receive=(turn,action,age=0)=>wall.receive({round:0,turn,marks:[],limit:paintLimit,action,age});
  const tick=()=>wall.tick(performance.now(),{x:0,z:0});
  receive(1,'paint');
  tick();
  receive(2,'no');
  tick();
  mix.ready=true;
  tick();
  assert.equal(notes.length,0);
  mix.limiter={};
  tick();
  tick();
  receive(2,'no');
  tick();
  assert.equal(notes.length,1);
  assert.deepEqual(notes[0].slice(0,2),[246.94,.065]);
  assert.equal(notes[0][2].place,paintPads[0]);
  receive(3,'paint',between+1);
  tick();
  receive(4,'paint');
  tick();
  assert.equal(notes.length,2);
  assert.deepEqual(notes[1].slice(0,2),[659.25,.095]);
  assert.equal(notes[1][2].place,paintPads[1]);
  receive(5,'no');
  wall.leave();
  receive(6,'paint');
  tick();
  assert.equal(notes.length,2);
});
test('one decision per turn and only compact, server-timed scores on change or join',()=>{
  const {a,b,viewer,room,wall,step,send,packets}=setup();
  assert.equal(send(a,'no'),false);
  step();
  assert.equal(packets.length,3);
  const first=packets.at(-1)[1];
  step(24);
  assert.equal(packets.length,3);
  assert.equal(send(viewer,'paint'),false);
  assert.equal(send(a,'erase'),false);
  const member=room.sessions.get(a);
  for (const [key,bad] of [['signedIn',false],['ready',false],['seat',1]]) {
    const prev=member[key];
    member[key]=bad;
    assert.equal(send(a,'paint'),false,key);
    member[key]=prev;
  }
  assert.equal(send(a,'paint',{round:0,turn:'0'}),false);
  assert.equal(send(a,'paint'),true);
  assert.equal(send(b,'no',first),false);
  step();
  assert.equal(send(b,'paint'),false);
  assert.equal(packets.length,6);
  assert.deepEqual(wall.state(),{round:0,turn:1,marks:[[0,lastFrame]]});
  assert.equal(packets.at(-1)[1].player,0);
  step(60);
  assert.equal(send(a,'no',first),false);
  const tampered={action:'paint',round:0,turn:1,age:1,marks:[],player:99};
  assert.equal(wall.press(room,b,tampered),true);
  assert.deepEqual(wall.state().marks,[[0,lastFrame],[1,paintFrame(61,1)]]);
  viewer.bufferedAmount=70000;
  step();
  assert.equal(packets.length,8);
  viewer.bufferedAmount=0;
  step();
  assert.equal(packets.at(-1)[0],viewer);
  assert.deepEqual(packets.at(-1)[1].marks,wall.state().marks);
  wall.leave(viewer);
  step(75);
  assert.equal(packets.at(-1)[1].age,77);
  assert.equal(packets.length,10);
});
test('no remote presses, no overlapping bowl games, no stale life or entry',()=>{
  const {a,room,wall,step,send,match}=setup();
  const p=match.seats[0].player;
  step();
  for (const key of ['bike','swimming','seaTicks','frozen','skyEntry','trampoline','balloon']) {
    p[key]=true;assert.equal(send(a,'no'),false);delete p[key];
  }
  p.alive=false;
  assert.equal(send(a,'no'),false);
  p.alive=true;
  match.bowlScheme='flower';
  assert.equal(send(a,'no'),false);
  match.bowlScheme=null;
  match.stageScheme='versus';
  assert.equal(send(a,'no'),false);
  match.stageScheme='practice';
  room.handoff=true;
  assert.equal(send(a,'no'),false);
  room.handoff=false;
  p.x=p.z=0;
  assert.equal(send(a,'paint'),false);
  Object.assign(p,body(paintPads[0]));
  wall.leave(a);
  assert.equal(send(a,'no'),false);
  step();
  assert.ok(send(a,'no'));
  assert.deepEqual(wall.state(),{round:0,turn:1,marks:[]});
});
test('a fresh landing counts once, walking, standing and concurrent jumps do not repeat it',()=>{
  const {wall,step,match,room,b,send}=setup();
  const [p,q]=match.seats.map(s=>s.player);
  const air=(body,height,vy)=>Object.assign(body,{onGround:false,y:CFG.eyeHeight+height,vy});
  const land=body=>Object.assign(body,{onGround:true,y:CFG.eyeHeight,vy:0});
  step();
  for (let i=0;i<40;i++) step();
  assert.equal(wall.state().turn,0);
  air(p,.07,-1);step();land(p);step();
  air(p,.5,-3);step();p.life++;land(p);step();
  room.sessions.get(b).signedIn=false;
  air(q,.5,-3);step();land(q);step();
  assert.equal(wall.state().turn,0);
  room.sessions.get(b).signedIn=true;
  air(p,.7,-2);air(q,.7,-2);step();
  land(p);land(q);step();
  assert.equal(wall.state().turn,1);
  assert.equal(wall.state().marks.length,0);
  step(60);
  air(p,.6,-1);step();
  assert.ok(send(b,'paint'));
  for(let i=0;i<40;i++) step();
  land(p);step();
  assert.equal(wall.state().turn,2,'a jump in flight cannot answer a newer turn');
  air(q,.9,1);step();air(q,.5,-2);step();land(q);step();
  for(let i=0;i<190;i++) step();
  assert.equal(wall.state().turn,3);
  assert.equal(wall.state().marks.length,2);
});
test('a jump into the face presses on contact, including on a slope, and never again on landing',()=>{
  const {wall,step,match}=setup();
  const pad=paintPads[1], player=match.seats[1].player;
  const ground=bowlHeight(pad.x,pad.z,14);
  assert.ok(ground>.2,'non-flat approach');
  const jump=(height,vy)=>{
    Object.assign(player,{onGround:height===0,y:CFG.eyeHeight+ground+height,vy});
    step();
  };
  jump(0,0);
  jump(.13,9);
  jump(.27,8);
  assert.equal(wall.state().turn,0);
  jump(.4,7);
  assert.equal(wall.state().turn,1);
  assert.equal(wall.state().marks.length,1);
  for (let i=0;i<30;i++) jump(2.1,0);
  jump(.11,-6);
  jump(0,0);
  assert.equal(wall.state().turn,1,'same jump was counted again after cooldown');
  assert.ok(!onPaintPad(pad,pad.x,pad.z,1.5),'sailing above the button');
  const x=(paintPads[0].x+pad.x)/2, z=(paintPads[0].z+pad.z)/2;
  Object.assign(player,{x,z});
  jump(.15,8); jump(.6,6); jump(.3,-5); jump(0,0);
  assert.equal(wall.state().turn,1,'the seam must not choose either button');
});
test('Spin keeps going while a completed stroke rests',()=>{
  const spin=paintOrder.indexOf('spin');
  assert.equal(paintFrame(between-1,spin),-1);
  assert.equal(paintFrame(720),lastFrame);
  assert.notEqual(paintFrame(720,spin),paintFrame(721,spin));
  assert.equal(paintFrame(720,spin),paintFrame(720+2160,spin));
});
test('save, rejoin and a full 37-mark picture with a deliberate next round',async t=>{
  const dir=await mkdtemp(join(tmpdir(),'rax-no-paint-test-'));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const s=setup(dir);
  await s.wall.load();
  s.step();
  for (let i=0;i<paintLimit;i++) {
    assert.ok(s.send(s.a,'paint'));
    s.step(i===5 ? 2693:42);
  }
  const final=s.wall.state();
  assert.equal(final.marks.length,37);
  assert.equal(final.marks[6][1],paintFrame(2693,6));
  assert.equal(s.send(s.a,'no'),false);
  await s.wall.flush();
  const back=setup(dir);
  await back.wall.load();
  back.step();
  assert.deepEqual(back.wall.state(),final);
  s.step(exhibition);
  assert.ok(s.send(s.b,'paint'));
  s.step(200);
  assert.equal(s.send(s.a,'paint',final),false);
  assert.deepEqual(s.wall.state(),{round:1,turn:0,marks:[]});
  await s.wall.flush();
  const onDisk=JSON.parse(await readFile(join(dir,'no-paint.json'),'utf8'));
  assert.deepEqual(onDisk.previous,final);
  assert.deepEqual(onDisk.paper,s.wall.state());
  const bad=JSON.stringify({...onDisk,paper:{...final,marks:[[1,8],[1,11]]}});
  await writeFile(join(dir,'no-paint.json'),bad);
  const corrupted=setup(dir);
  await corrupted.wall.load();
  corrupted.step();
  assert.equal(corrupted.send(corrupted.a,'no'),false);
  assert.equal(await readFile(join(dir,'no-paint.json'),'utf8'),bad);
});
