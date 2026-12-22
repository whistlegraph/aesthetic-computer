import test from 'node:test';
import assert from 'node:assert/strict';
import {mkdtemp,readFile,rm,writeFile} from 'node:fs/promises';
import {join} from 'node:path';
import {tmpdir} from 'node:os';
import {CFG} from '../world.mjs';
import {bowlLevel,FULL_AT} from '../bowl-ship.mjs';
import {createPanels,painter,panelAxes,panelHit} from '../panel.mjs';
import {bowlHeight} from '../skate-bowl.mjs';
import {paintButtons,paintGlass,handPose} from '../no-paint-model.mjs';
import {noPaintDisplay,climbNote} from '../no-paint-client.mjs';
import {noPaintRoom} from '../no-paint-room.mjs';
import {aimPaintTarget,canReachPad,onPaintPad,paintApproach,paintPadAt,paintPads,paintScreen,
  paintOrder,paintFrame,paintLimit,between,lastFrame,exhibition,nextPaintTurn} from '../no-paint.mjs';
import {paintRecordings} from '../no-paint-sound.mjs';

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
test('the strip animates a wagging hand, progress and the finish without touching the picture',()=>{
  const {cols,rows}=paintScreen, g=painter(cols,rows);
  const art=g.screen.pixels.subarray(0,cols*cols*4);
  const bar=g.screen.pixels.subarray(art.length);
  const draw=(aim,pressed,closed,fx)=>{ paintButtons(g,aim,pressed,closed,fx); return bar.slice(); };
  const fx={now:0,since:5000,action:'paint',kept:0,number:1,total:10000};
  // The finger leans left, stands, leans right and stands again over No. It stays up over Paint.
  assert.deepEqual([0,2,4,6,8].map(beat=>handPose('no',beat)),[0,1,2,1,0]);
  assert.deepEqual([0,2,4,6].map(beat=>handPose('paint',beat)),[1,1,1,1]);
  const hand={x:20,y:140}, plain=draw('no',undefined,false,{...fx,now:1000});
  const left=draw('no',undefined,false,{...fx,now:1000,hand}), right=draw('no',undefined,false,{...fx,now:1000+4*83,hand});
  assert.notDeepEqual(left,plain);
  assert.notDeepEqual(left,right);
  // The pointer may sit on the top row of the bar. The hand still stays below the picture.
  draw('paint',undefined,false,{...fx,hand:{x:100,y:cols}});
  // Each kept mark lights one more pip. A release throws flecks for a moment.
  assert.notDeepEqual(draw(undefined,undefined,false,{...fx,kept:1}),draw(undefined,undefined,false,fx));
  assert.notDeepEqual(draw(undefined,'paint',false,{...fx,since:100}),draw(undefined,'paint',false,{...fx,since:5000}));
  // The finished picture gets a moving banner. A screen closed for another game stays grey.
  const party={...fx,kept:paintLimit,complete:true,celebrate:true};
  assert.notDeepEqual(draw(undefined,undefined,true,party),draw(undefined,undefined,true,{...party,celebrate:false}));
  assert.notDeepEqual(draw(undefined,undefined,true,party),draw(undefined,undefined,true,{...party,now:400}));
  assert.ok(art.every(v=>v===255));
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
  // No is two falling notes. Both come from its pad.
  assert.equal(notes.length,2);
  assert.deepEqual(notes[0].slice(0,2),[246.94,.065]);
  assert.equal(notes[1][0],196);
  assert.ok(notes.every(n=>n[2].place===paintPads[0]));
  receive(3,'paint',between+1);
  tick();
  receive(4,'paint');
  tick();
  assert.equal(notes.length,4);
  assert.deepEqual(notes[2].slice(0,2),[659.25,.095]);
  assert.equal(notes[2][2].place,paintPads[1]);
  assert.equal(notes[3][0],climbNote(0));
  receive(5,'no');
  wall.leave();
  receive(6,'paint');
  tick();
  assert.equal(notes.length,4);
  // The grace note climbs two octaves by the last mark, which rings a fanfare from the screen.
  assert.ok(climbNote(36)>climbNote(18) && climbNote(18)>climbNote(0));
  assert.equal(climbNote(36),659.25*4);
  const full=Array.from({length:paintLimit},(_,i)=>[i,1]);
  wall.receive({round:0,turn:paintLimit+6,marks:full,limit:paintLimit,action:'paint',age:0});
  tick();
  const fanfare=notes.slice(5);
  assert.equal(fanfare.length,9);
  assert.ok(fanfare.every(n=>n[2].place===paintScreen));
  // The next press clears the wall with one falling note.
  wall.receive({round:1,turn:0,marks:[],limit:paintLimit,action:'no',age:0});
  tick();
  assert.deepEqual(notes.slice(14).map(n=>n[0]),[246.94,1174.66]);
  // Settling on a choice ticks once, for this player only.
  wall.panel.aim='paint';
  tick();
  tick();
  assert.equal(notes.length,17);
  assert.equal(notes[16][2].place,undefined);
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
  assert.deepEqual(wall.state(),{round:0,turn:1,marks:[[0,lastFrame]],base:'blank'});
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
test('a bowl swimmer can focus and choose, but floating up into a pad never votes',()=>{
  const {a,wall,step,match,send}=setup();
  const p=match.seats[0].player;
  Object.assign(p,paintApproach(0),{swimming:true,onGround:false,y:bowlLevel(FULL_AT)+.48});
  step();
  assert.ok(paintPads.every(pad=>canReachPad(p,pad)));
  p.y=3.85; // The water leans toward the screen as the ship rolls.
  assert.ok(paintPads.every(pad=>canReachPad(p,pad)));
  assert.equal(canReachPad({...p,swimming:false},paintPads[0]),false);
  assert.equal(canReachPad({...p,y:5},paintPads[0]),false);
  assert.ok(send(a,'no'));
  step(60);
  Object.assign(p,{x:paintPads[1].x,z:paintPads[1].z,y:CFG.eyeHeight,vy:3});
  step();
  p.y+=.4;
  step();
  assert.equal(wall.state().turn,1);
  p.seaTicks=1;
  assert.equal(send(a,'paint'),false);
  delete p.seaTicks;
  assert.ok(send(a,'paint'));
});
test('no remote presses, no overlapping bowl games, no stale life or entry',()=>{
  const {a,room,wall,step,send,match}=setup();
  const p=match.seats[0].player;
  step();
  for (const key of ['bike','seaTicks','frozen','skyEntry','trampoline','balloon']) {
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
  assert.deepEqual(wall.state(),{round:0,turn:1,marks:[],base:'blank'});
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
  assert.equal(wall.state().turn,paintOrder.indexOf('rect'));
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
test('the wall selects six drawing tools and offers Spin only after two marks',()=>{
  const {a,step,send,wall}=setup();
  step();
  const play=action=>{
    const {turn}=wall.state();
    assert.ok(send(a,action));
    step(42);
    assert.ok(wall.state().turn>turn);
    return paintOrder[turn%paintOrder.length];
  };
  const tools=['line','softy','stamp','rect','triangle','ellipse'];
  assert.deepEqual(Array.from({length:12},()=>play('no')),[...tools,...tools]);
  assert.deepEqual(Array.from({length:7},()=>play('paint')),
    ['line','softy','stamp','rect','spin','triangle','ellipse']);
  assert.deepEqual(wall.state().marks.map(([n])=>n),[74,75,76,79,80,84,87]);
  for (const brush of [...tools,'spin']) assert.ok(paintRecordings[brush]);
  assert.equal(nextPaintTurn(5,1),10);
  assert.equal(nextPaintTurn(5,2),6);
});
test('each sound comes from the original Construct project',async()=>{
  const root=new URL('../../system/public/nopaint.art/',import.meta.url);
  const {project}=JSON.parse(await readFile(new URL('data.json',root)));
  const names=new Set(project[7].map(([name])=>name));
  for (const name of Object.values(paintRecordings)) {
    assert.ok(names.has(name),name);
    assert.ok((await readFile(new URL('media/'+name+'.webm',root))).length>0);
  }
});
test('Spin keeps going while a completed stroke rests',()=>{
  const spin=paintOrder.indexOf('spin');
  assert.equal(paintFrame(between-1,spin),-1);
  assert.equal(paintFrame(720),lastFrame);
  assert.notEqual(paintFrame(720,spin),paintFrame(721,spin));
  assert.equal(paintFrame(720,spin),paintFrame(720+2160,spin));
});
test('older paintings keep their original paper while an empty wall starts blank',async t=>{
  const dir=await mkdtemp(join(tmpdir(),'rax-no-paint-legacy-'));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const previous={round:0,turn:paintLimit,marks:paintOrder.map((_,i)=>[i,1])};
  for (const marks of [[],[[0,42]]]) {
    const paper={round:1,turn:1,marks};
    await writeFile(join(dir,'no-paint.json'),JSON.stringify({version:1,paper,previous}));
    const s=setup(dir);
    await s.wall.load();
    s.step();
    assert.equal(s.packets[0][1].base,marks.length?'garden':'blank');
    assert.equal(s.wall.paintings().paintings[0].base,'garden');
    await s.wall.flush();
  }
});
test('a saved full-palette turn finishes in place before the next simple brush',async t=>{
  const dir=await mkdtemp(join(tmpdir(),'rax-no-paint-palette-'));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const paper={round:3,turn:9,marks:[[3,500],[4,60],[7,74]],base:'blank'};
  await writeFile(join(dir,'no-paint.json'),JSON.stringify({version:1,paper}));
  const s=setup(dir);
  await s.wall.load();
  s.step();
  assert.deepEqual(s.wall.state(),paper);
  assert.ok(s.send(s.b,'paint'));
  const after=s.wall.state();
  assert.equal(after.turn,10);
  assert.deepEqual(after.marks,[...paper.marks,[9,paintFrame(exhibition,9)]]);
  await s.wall.flush();
  const back=setup(dir);
  await back.wall.load();
  assert.deepEqual(back.wall.state(),after);
});
test('save, rejoin and a full 37-mark picture with a deliberate next round',async t=>{
  const dir=await mkdtemp(join(tmpdir(),'rax-no-paint-test-'));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const s=setup(dir);
  await s.wall.load();
  s.step();
  for (let i=0;i<paintLimit;i++) {
    assert.ok(s.send(s.a,'paint'));
    s.step(s.wall.state().turn===6 ? 2693:42);
  }
  const final=s.wall.state();
  assert.equal(final.marks.length,37);
  assert.deepEqual(final.marks[4],[6,paintFrame(2693,6)]);
  assert.equal(s.send(s.a,'no'),false);
  await s.wall.flush();
  const back=setup(dir);
  await back.wall.load();
  back.step();
  assert.deepEqual(back.wall.state(),final);
  // The finished picture is on the shelf, numbered, and a restart finds it there once.
  const shelf=JSON.parse(await readFile(join(dir,'raxbowl-paintings.json'),'utf8'));
  assert.equal(shelf.paintings.length,1);
  assert.deepEqual({...shelf.paintings[0],finishedAt:0},{...final,finishedAt:0});
  assert.ok(Date.now()-shelf.paintings[0].finishedAt<60000);
  assert.deepEqual(back.wall.paintings(),{total:1,limit:paintLimit,paintings:[{number:1,...shelf.paintings[0]}]});
  s.step(exhibition);
  assert.ok(s.send(s.b,'paint'));
  s.step(200);
  assert.equal(s.send(s.a,'paint',final),false);
  assert.deepEqual(s.wall.state(),{round:1,turn:0,marks:[],base:'blank'});
  await s.wall.flush();
  // An unfinished round is not a painting. The next finished one is listed first.
  assert.equal(s.wall.paintings().total,1);
  for (let i=0;i<paintLimit;i++) {
    assert.ok(s.send(s.a,i%2 ? 'paint':'no'));
    s.step(42);
  }
  while (s.wall.state().marks.length<paintLimit) {
    assert.ok(s.send(s.a,'paint'));
    s.step(42);
  }
  const second=s.wall.state();
  assert.deepEqual(s.wall.paintings().paintings.map(p=>p.number),[2,1]);
  assert.deepEqual(s.wall.paintings(1).paintings.map(p=>p.number),[2]);
  assert.deepEqual(s.wall.paintings(5,2).paintings.map(p=>p.number),[1]);
  s.step(exhibition);
  assert.ok(s.send(s.b,'paint'));
  s.step(200);
  await s.wall.flush();
  // A wall saved before the shelf existed puts its finished pictures there on the next start.
  await rm(join(dir,'raxbowl-paintings.json'));
  const moved=setup(dir);
  await moved.wall.load();
  assert.deepEqual(moved.wall.paintings().paintings.map(p=>[p.number,p.finishedAt]),[[2,0]]);
  assert.deepEqual(moved.wall.paintings().paintings[0].marks,second.marks);
  const onDisk=JSON.parse(await readFile(join(dir,'no-paint.json'),'utf8'));
  assert.deepEqual(onDisk.previous,second);
  assert.deepEqual(onDisk.paper,s.wall.state());
  const bad=JSON.stringify({...onDisk,paper:{...final,marks:[[1,8],[1,11]]}});
  await writeFile(join(dir,'no-paint.json'),bad);
  const corrupted=setup(dir);
  await corrupted.wall.load();
  corrupted.step();
  assert.equal(corrupted.send(corrupted.a,'no'),false);
  assert.equal(await readFile(join(dir,'no-paint.json'),'utf8'),bad);
});
