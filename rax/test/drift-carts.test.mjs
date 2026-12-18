import {test} from 'node:test';
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {readFile} from 'node:fs/promises';
import {advance,collide,countdown,drive,finish,grid,idle,timeLimit} from '../pieces/drift-rules.mjs';
import {angle,road,length,roadHalf,separation,step,stations} from '../pieces/drift-track.mjs';
import {driftRoom} from '../drift-room.mjs';
import {boot,sim,paint,shared} from '../pieces/drift-carts.mjs';
import {createRaxServer} from '../server.mjs';
import {validateGame} from '../../system/public/oskie/format.mjs';

const gas={turn:0,buttons:1}, both=[gas,gas], lift=[idle,idle];
function racing() {
  const g=grid();
  for(let i=0;i<=countdown;i++)advance(g,both);
  assert.equal(g.mode,'race');
  assert.equal(g.frame,0);
  return g;
}

test('the start line closes the same banked, arc-length track on every lap',()=>{
  assert.ok(length>900 && length<940);
  assert.ok(Math.abs(separation(.1,length-.2)-.3)<1e-6);
  assert.ok(Math.abs(separation(length-.2,.1)+.3)<1e-6);
  for(let i=-2;i<stations;i++) {
    const s=i*step, a=road(s), b=road(s+step), next=road(s+length);
    const between=Math.hypot(a.x-b.x,a.y-b.y,a.z-b.z);
    assert.ok(Math.abs(between-step)<.02);
    assert.ok(Math.abs(angle(b.yaw-a.yaw))<.3);
    assert.ok(Math.abs(a.bank)<=.12 && Math.abs(a.curve)*roadHalf<.75);
    for(const key of ['x','y','z','s','c','bank','grade','curve'])
      assert.ok(Math.abs(a[key]-next[key])<1e-6,key);
  }
});

test('two separate starts, three lights and a fresh start after a departure',()=>{
  const g=grid();
  for(let i=0;i<400;i++)advance(g,both,1);
  assert.equal(g.mode,'wait');
  assert.equal(g.ready,1);
  assert.deepEqual(g.cars.map(c=>c.s),[0,0]);
  advance(g,[idle,gas],3);
  assert.equal(g.mode,'count');
  assert.equal(g.frame,-countdown);
  for(let i=0;i<countdown;i++)advance(g,both);
  assert.equal(g.mode,'race');
  advance(g,both);
  assert.ok(g.cars.every(c=>c.s>0));
  advance(g,both,2);
  assert.deepEqual(g,grid(2));
});

test('keyboard, touch and controller inputs steer, accelerate and brake',()=>{
  assert.deepEqual(drive(['KeyD','Space','KeyW']),{turn:100,buttons:3});
  assert.deepEqual(drive(['ArrowUp','ArrowLeft']),{turn:-100,buttons:1});
  assert.deepEqual(drive([],{leftX:.62,down:['RightTrigger','LeftTrigger']}),{turn:62,buttons:3});
  assert.deepEqual(drive([],{leftX:-.03,down:['A']}),gas);
  assert.deepEqual(drive([],null,{x:128,y:120,down:true}),gas);
  assert.deepEqual(drive([],null,{x:3,y:219,down:true}),{turn:-100,buttons:3});
  assert.deepEqual(drive([],null,{x:-1,y:212,down:true}),idle);
});

test('a charged slide gives a boost on release, a hard wall strike cancels it',()=>{
  const g=racing(), c=g.cars[0];
  Object.assign(c,{x:-3,v:20});
  for(let n=0;n<22;n++)advance(g,[{turn:64,buttons:3},idle]);
  assert.ok(c.slip>.32);
  advance(g,[gas,idle]);
  assert.ok(c.boost>0 && !c.slip);
  Object.assign(c,{x:roadHalf-.8,u:13,v:28});
  advance(g,[gas,idle]);
  assert.ok(c.u<0 && c.v<22 && c.x<roadHalf-.8);
  assert.equal(c.boost,0);
  assert.equal(c.crashes,1);
  assert.equal(c.hard,42);
  for(let n=0;n<43;n++)advance(g,lift);
  assert.equal(c.hard,0);
});

test('opposing bumpers collide across a lap boundary, a finished driver is a ghost',()=>{
  const g=racing(), [a,b]=g.cars;
  Object.assign(a,{x:-.64,s:length-.07,u:9,v:22});
  Object.assign(b,{x:.64,s:.07,u:-8,v:21});
  collide(a,b);
  assert.ok(a.u<0 && b.u>0 && a.spin===-b.spin);
  assert.ok(a.v<22 && b.v<21);
  assert.equal(a.crashes,1);
  assert.equal(b.crashes,1);
  Object.assign(a,{time:200,x:0,s:finish});
  Object.assign(b,{x:.1,s:length});
  const before=structuredClone(g);
  collide(a,b);
  assert.deepEqual(g,before);
});

test('photo finish resolves a shared frame and rematch needs both drivers to release and press',()=>{
  const g=racing();
  g.frame=3456;
  for(const [i,c] of g.cars.entries())Object.assign(c,{s:finish-.32+i*.19,v:28,lap:1600});
  advance(g,both);
  assert.equal(g.mode,'podium');
  assert.equal(g.winner,1);
  assert.ok(g.cars[1].time<g.cars[0].time);
  for(let n=0;n<120;n++)advance(g,both);
  assert.equal(g.mode,'podium');
  advance(g,lift);advance(g,[gas,idle]);
  assert.equal(g.mode,'wait');
  assert.equal(g.ready,1);
  advance(g,both);
  assert.equal(g.mode,'count');
  assert.equal(g.winner,-1);
  assert.deepEqual(g.cars,grid().cars);
});

test('a second driver has ten seconds to finish and an abandoned race times out',()=>{
  const g=racing();
  g.frame=3550;
  Object.assign(g.cars[0],{s:finish-.04,v:27,lap:1630});
  advance(g,both);
  assert.equal(g.mode,'race');
  assert.equal(g.winner,0);
  for(let n=0;n<601;n++)advance(g,lift);
  assert.equal(g.mode,'podium');
  assert.equal(g.cars[1].time,0);
  const late=racing();
  late.frame=timeLimit-1;
  advance(late,lift);
  assert.equal(late.mode,'podium');
  assert.equal(late.winner,-1);
});

function runRace(style) {
  const game=racing();
  for(let i=0;i<timeLimit && game.mode==='race';i++) {
    const hands=game.cars.map((c,index)=>{
      if(style==='straight')return gas;
      const curve=road(c.s+c.v*.25).curve;
      const drift=style==='drift' && Math.abs(curve)>.023 && c.v>18 && c.slip<.87;
      const steer=curve*c.v*c.v*.75/4.4-(c.x-(index?1.8:-1.8))*.9-c.u*.32;
      let turn=steer/(Math.max(4,c.v)*(drift ? .72 : .55));
      if(drift)turn=Math.sign(turn)*Math.max(.26,Math.abs(turn));
      return {turn:Math.round(100*Math.max(-1,Math.min(1,turn))),buttons:drift?3:1};
    });
    advance(game,hands);
    assert.ok(game.cars.every(c=>c.v>=0 && c.v<=39 && Math.abs(c.x)<roadHalf));
  }
  assert.equal(game.mode,'podium');
  assert.ok(game.cars.every(c=>c.time>c.lap && c.lap>0 && c.s===finish));
  return game;
}
test('a repeatable two-lap run rewards steering and a timed drift',()=>{
  const straight=runRace('straight'), turn=runRace('turn'), drift=runRace('drift');
  assert.ok(drift.cars[0].time<turn.cars[0].time);
  assert.ok(turn.cars[0].time<straight.cars[0].time);
  assert.deepEqual(drift,runRace('drift'));
});

function pool() {
  const room=driftRoom((ws,text)=>{
    assert.ok(text.length<1400);
    assert.ok(!text.includes('private-'));
    ws.log.push(JSON.parse(text));
  });
  const join=()=>{
    const ws={log:[],bufferedAmount:0};
    room.watch(ws,true);
    return ws;
  };
  return {room,join};
}
test('room requires unique people, a live subscription and valid controls, and never accepts positions',()=>{
  const {room,join}=pool(), a=join(),b=join();
  const start=(ws,seat,side,account=seat,extra={})=>
    room.input(ws,seat,'private-'+account,{...gas,side,...extra},100);
  assert.equal(start({},0,0),false);
  for(const invalid of [{side:5},{turn:1.1},{buttons:4},{turn:-101},{buttons:0}])
    assert.equal(start(a,0,0,0,invalid),false);
  assert.ok(start(a,0,0));
  assert.equal(start(a,1,1),false);
  assert.equal(start(b,1,0),false);
  assert.equal(start(b,0,1),false);
  assert.equal(start(b,1,1,0),false);
  assert.ok(start(b,1,1,1,{s:finish,time:2,winner:1}));
  room.step(120);
  const {race,seats}=a.log.at(-1);
  assert.deepEqual(seats,[0,1]);
  assert.equal(race.mode,'count');
  assert.equal(race.winner,-1);
  assert.deepEqual(race.cars,grid().cars);
  assert.deepEqual(a.log,b.log);
  room.leave(a);
  assert.ok(!room.driving(a));
  assert.deepEqual(b.log.at(-1).seats,[-1,1]);
  assert.deepEqual(b.log.at(-1).race,grid(2));
  assert.equal(start(a,0,0),false);
  room.step(3200);
  assert.deepEqual(b.log.at(-1).seats,[-1,-1]);
});

test('room retains taps shorter than a tick, skips slow viewers, releases stale controls',()=>{
  const {room,join}=pool(), a=join(),b=join(),viewer=join();
  for(const [i,p] of [a,b].entries()) {
    assert.ok(room.input(p,i,'private-'+i,{...gas,side:i},0));
    assert.ok(!room.input(p,i,'private-'+i,{...idle,side:i},1));
    assert.ok(room.input(p,i,'private-'+i,{...idle,side:i},14));
  }
  viewer.bufferedAmount=1e5;
  room.step(16);
  assert.equal(a.log.at(-1).race.mode,'count');
  assert.equal(viewer.log.length,1);
  viewer.bufferedAmount=0;
  for(let t=1;t<130;t++)room.step(16+t*17);
  assert.ok(a.log.length>viewer.log.length*2);
  assert.ok(room.input(a,0,'private-0',{...gas,side:0},2500));
  room.step(3020);
  assert.deepEqual(a.log.at(-1).seats,[0,-1]);
  assert.equal(a.log.at(-1).race.mode,'wait');
  room.step(5550);
  assert.deepEqual(a.log.at(-1).seats,[-1,-1]);
});

test('portable game separates mirrored keys and draws both views, each network display has no local clock',()=>{
  const g=boot(), draws=[];
  const api={
    keys:()=>['KeyW'],pad:()=>({connected:true,down:['ArrowUp']}),tone(){},
    view:()=>({width:1920,height:1080}),wipe(){},circle(){},line(){},box(){},triangle(){},
    bitmap:(px,w,h,x,y,size)=>draws.push({x,y,size,px:px.slice()}),
  };
  for(let i=0;i<100;i++)sim(api);
  assert.equal(g.mode,'wait');
  assert.equal(g.ready,1);
  api.keys=()=>['KeyW','ArrowUp'];
  sim(api);
  assert.equal(g.mode,'count');
  paint(api);
  assert.equal(draws.length,2);
  assert.ok(draws[0].x+draws[0].size<draws[1].x);
  assert.notDeepEqual(draws[0].px,draws[1].px);
  api.view=()=>({width:540,height:1080});
  paint(api);
  assert.ok(draws[2].y+draws[2].size<draws[3].y);
  boot();
  const room=racing();
  const before=structuredClone(room);
  shared({race:room,side:1,occupied:false});
  api.sharedDisplay=true;
  api.view=()=>({width:256,height:256});
  sim(api);paint(api);
  assert.deepEqual(room,before);
  assert.equal(draws.length,5);
  assert.ok(draws[4].px.every((v,i)=>i%4!==3 || v===255));
});

test('standalone download contains the same playable source and all relative imports',async()=>{
  const app=createRaxServer({guests:true,listHandles:async()=>[]});
  try {
    await app.ready;
    app.server.listen(0,'127.0.0.1');
    await once(app.server,'listening');
    const response=await fetch('http://127.0.0.1:'+app.server.address().port+'/oskie/examples/drift-carts.oskie');
    assert.equal(response.status,200);
    const game=validateGame(await response.json());
    assert.equal(game.manifest.slug,'drift-carts');
    for(const [name,file] of Object.entries(game.files)) {
      const source=name==='game.mjs' ? 'drift-carts.mjs' : name;
      assert.equal(file.text,await readFile(new URL('../pieces/'+source,import.meta.url),'utf8'));
      for(const [,path] of file.text.matchAll(/from ['"]\.\/(.*?)['"]/g))assert.ok(game.files[path],path);
    }
  } finally {await app.close();}
});
