import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { execFile, execFileSync } from 'node:child_process';
import { promisify } from 'node:util';
import { randomUUID } from 'node:crypto';
import { fileURLToPath } from 'node:url';
import { mkdtemp, readFile, readdir, stat, utimes, writeFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';

// Run on the shipping bowl, including the tide and the actual game stones.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { COMPETITIVE, STAGE, HZ, CFG, STAGE_HALF, roofBoxes, PROTOCOL, SCHEME_LEAD } = await import('../world.mjs');
const { Room } = await import('../room.mjs');
const { CourtReview, trimClips } = await import('../court-review.mjs');
const { ScoreStore } = await import('../scores.mjs');
const { FairPlay, games, RULES } = await import('../fair-play.mjs');
const { canSee, courtView } = await import('../competitive-view.mjs');
const { createRaxServer, createRaxHomeServer } = await import('../server.mjs');
const { createBowlSoccer, SERVE } = await import('../bowl-soccer.mjs');
const { BALL } = await import('../ball.mjs');
const { RACK, ROCKET_BUTTON } = await import('../raxette.mjs');
const { OBBY_BUTTON } = await import('../obby.mjs');
const { FLOWER_BUTTON, HEADS_BUTTON } = await import('../bank-stone.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');
const { bodyRows, BodyTracks } = await import('../net.mjs');
const { MovementInput } = await import('../movement-input.mjs');
const { rejoinKey } = await import('../rejoin.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const stones = {rocket:ROCKET_BUTTON, soccer:SERVE, saber:RACK, obby:OBBY_BUTTON, flower:FLOWER_BUTTON, 'flying-heads':HEADS_BUTTON};
const dry = () => Date.UTC(2026,11,13);
const wall = {xMin:-.2,xMax:.2,zMin:-4,zMax:4,yMin:0,yMax:6};
function place(m, seat, game) {
  const stone = stones[game], scale = 1 - 2.65/Math.hypot(stone.x,stone.z);
  const x = stone.x*scale, z = stone.z*scale;
  Object.assign(m.seats[seat].player, {x, z, y:CFG.eyeHeight+bowlHeight(x,z,STAGE_HALF),
    vx:0,vy:0,vz:0,onGround:true,skyEntry:false,alive:true});
}
function joinPlayer(room, handle, accountId = 'test-'+handle) {
  const r = room.add({}, true);
  Object.assign(r,{handle,accountId,ready:true,signedIn:true});
  room.assign(handle);
  return r;
}
function court({guests=false, count=2, official=true, scores=new ScoreStore(), review} = {}) {
  const room = new Room(()=>{}, {guests, competitive:true});
  room.key = COMPETITIVE;
  const m = room.match;
  m.half = STAGE_HALF;
  m.now = dry;
  m.setWalls(roofBoxes(STAGE_HALF, COMPETITIVE));
  m.setStageScheme('practice');
  m.soccer = true;
  m.bowlBall = createBowlSoccer(m);
  const fair = room.fairPlay = new FairPlay(room,scores,{official,review});
  const players = Array.from({length:count},(_,i) => joinPlayer(room,'player'+i));
  const start = (game='rocket') => {
    const turn = m.bowlTurn;
    for (const seat of game==='rocket' || game==='saber' ? [0,1] : [0]) {
      place(m,seat,game);
      assert.ok(m.pressStone(game,seat,turn),game+' '+seat);
    }
    return fair.status;
  };
  const step = () => { m.bowlBall.step(); m.step(); fair.step(); m.syncBowl(); };
  return {room,m,fair,scores,players,start,step};
}

test('all bowl games settle only the simulation outcome once under the same rules',()=>{
  assert.deepEqual(Object.keys(games).sort(), Object.keys(stones).sort());
  for (const game of Object.keys(games)) {
    const {m,fair,scores,start,step} = court();
    const original = start(game);
    assert.equal(original.status,'live',game);
    assert.equal(original.rules,RULES);
    assert.equal(m.pressStone(game,0,0),false,'previous turn');
    assert.equal(m.flight(),null);
    assert.deepEqual(scores.standings(game),[]);
    m.tick += SCHEME_LEAD;
    if (game==='rocket' || game==='saber') m.damage(1,1000,0);
    if (game==='obby') Object.assign(m.obby,{summitAt:m.tick,winner:m.seats[0]});
    if (game==='flower') m.flower.clearedBy = [0];
    if (game==='flying-heads') m.resetWaves('won');
    if (game==='soccer') {
      for (let i=0;i<4*HZ && m.bowlBall.panels.phase !== 'play';i++) step();
      assert.equal(m.bowlBall.panels.phase,'play');
      Object.assign(m.bowlBall.ball,{x:-9,y:BALL.r,z:SERVE.z,vx:0,vy:0,vz:0});
      m.seats[0].ballSteps = [{life:m.seats[0].player.life,x:-8.45,y:CFG.eyeHeight,z:SERVE.z,vx:-6,vz:0},
        {life:m.seats[0].player.life,x:-8,y:CFG.eyeHeight,z:SERVE.z}];
      Object.assign(m.seats[0].player,{x:-8,y:CFG.eyeHeight,z:SERVE.z});
      step();
      assert.equal(m.bowlBall.panels.lastTouch,0);
      for (let i=0;i<5*HZ && m.bowlBall.panels.phase==='play';i++) step();
      assert.equal(m.bowlBall.panels.winner,0);
    }
    for (let i=0;i<10;i++) fair.step();
    assert.equal(fair.status.id,original.id);
    assert.equal(fair.status.status,'verified',game);
    assert.equal(fair.status.verification,'server-verified');
    assert.deepEqual(fair.status.winners,game==='flying-heads' ? [0,1] : [0]);
    assert.deepEqual(scores.standings(game),game==='flying-heads' ? [['@player0',1],['@player1',1]] : [['@player0',1]]);
    assert.ok(!JSON.stringify(fair.status).includes('test-player'));
  }
});

test('an account on the walk cannot turn solo Raxball into a verified match',()=>{
  const {m, start, fair, step, scores} = court();
  Object.assign(m.seats[1].player,{x:15,z:0,y:4.1+CFG.eyeHeight});
  assert.equal(start('soccer').status,'practice');
  assert.deepEqual(m.bowlBall.panels.players,[0]);
  assert.equal(m.seats[1].player.raxball,false);
  const saved=m.bowlBall.checkpoint();
  m.bowlBall.restore({...saved,phase:'drop',lastTouch:0,winner:0,entry:{tick:2,x:0,y:0,z:0,dip:0}});
  step();
  assert.equal(fair.status.status,'practice');
  assert.deepEqual(scores.standings('soccer'),[]);
});

test('a duplicate, solo run or unofficial clock cannot create verified wins',()=>{
  for (const settings of [{guests:true},{official:false},{count:1}]) {
    const {m,room,fair,start,scores} = court(settings);
    assert.equal(start('obby').status,'practice');
    Object.assign(m.obby,{summitAt:m.tick,winner:m.seats[0]});
    fair.step();
    assert.deepEqual(scores.standings('obby'),[]);
    assert.equal(room.stand(room.add({},true)),false);
  }
  const {room,m,fair,scores} = court({count:1});
  assert.equal(joinPlayer(room,'alias','test-player0').seat,-1);
  place(m,0,'rocket');
  assert.ok(m.pressStone('rocket',0,0));
  assert.equal(fair.live,null);
  m.damage(0,1000,0);
  fair.step();
  assert.deepEqual(scores.standings('rocket'),[]);
});

test('a new visit cannot inherit a round or the last touch, while same-account handover keeps it',()=>{
  for (const game of Object.keys(games)) {
    const {room,m,fair,scores,players,start} = court();
    const {id} = start(game);
    const next = joinPlayer(room,'player0');
    assert.equal(next.seat,0);
    assert.equal(players[0].seat,-1);
    assert.equal(fair.live?.id,id);
    const queued = joinPlayer(room,'third');
    assert.equal(queued.seat,-1);
    room.remove(players[1].ws);
    assert.equal(queued.seat,1);
    assert.equal(fair.status.status,'interrupted',game);
    assert.equal(m.bowlScheme,null);
    assert.equal(m.bowlBall.active,false);
    assert.equal(m.flight(),null);
    fair.step();
    assert.deepEqual(scores.standings(game),[]);
  }
});

test('the atomic score file separates normal scores, verified wins, versions and retries',async t=>{
  const dir = await mkdtemp(join(tmpdir(),'rax-standings-'));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const scores = new ScoreStore(dir);
  const {start,fair,m,players} = court({scores});
  scores.count({handle:'player0'},42);
  start();
  m.tick += SCHEME_LEAD;
  m.damage(1,1000,0);
  fair.step();
  const receipt = fair.status, row = {id:rejoinKey(players[0]),handle:'player0'};
  assert.equal(scores.recordWins(receipt,[row]),false);
  await scores.close();
  assert.ok(!(await readFile(join(dir,'scores.json'),'utf8')).includes('test-player'));
  const next = new ScoreStore(dir);
  await next.load();
  assert.equal(next.recordWins(receipt,[row]),false);
  assert.deepEqual(next.standings('rocket'),[['@player0',1]]);
  assert.equal(next.person({handle:'player0'}).k,42);
  assert.equal(next.recordWins({...receipt,id:'a'.repeat(36)},[row]),false);
  assert.equal(next.recordWins({...receipt,id:randomUUID(),rules:0},[row]),false);
  assert.equal(next.recordWins({...receipt,id:randomUUID(),game:'__proto__'},[row]),false);
  await next.close();
});

test('cover withholds a body, hand, attack, pickup, bike and movement rows from every projected view',()=>{
  const {m,start,room} = court();
  start();
  const other = m.seats[1].player;
  Object.assign(other,{x:6.12345,z:0});
  m.setWalls([...m.walls,wall]);
  const at = {x:other.x,y:other.y,z:other.z};
  m.emit('launch',{seat:1,at,rox:1,launcher:true});
  m.emit('shot',{seat:1,at,beam:at});
  m.emit('blast',{seat:0,at:{x:-4,y:2,z:0},rocket:{hits:[{seat:1,at}]}});
  const full = m.snapshot();
  full.items.push({id:'borrowed',wearer:1,...at},{id:'grabbing',grabber:1,...at});
  full.bikes = [['bike',at.x,at.y,at.z,0,1]];
  full.rockets = [{owner:1,...at},{owner:1,x:-4,y:2,z:0}];
  full.bullets = [{owner:1,...at}];
  full.duel.moves = [{name:'slash'},{name:'parry'}];
  full.stains = [at];
  full.obby={song:'fire',steps:[[1,2,10]],scores:[[1,2]],hits:[[1,2,1,.5]]};
  const view = courtView(room,full,0), waiting = courtView(room,full,-1);
  assert.equal(view.court.status,'live');
  assert.equal(view.players[1],null);
  assert.deepEqual(view.obby.steps,[]);
  assert.deepEqual(view.obby.scores,[]);
  assert.deepEqual(view.obby.hits,[]);
  assert.deepEqual(full.obby.steps,[[1,2,10]]);
  assert.equal(view.players[0].seat,0);
  assert.equal(bodyRows(view).length,1);
  assert.equal(view.items.length,1);
  assert.equal(view.items[0].holder,0);
  assert.deepEqual(view.duel.moves,[{name:'slash'},null]);
  assert.equal(view.rockets.length,1);
  assert.equal(view.rockets[0].x,-4);
  assert.equal(view.bullets.length,0);
  assert.equal(view.events.find(e=>e.type==='launch').at,undefined);
  assert.ok(!JSON.stringify(view).includes(String(at.x)));
  assert.ok(!JSON.stringify(waiting).includes(String(at.x)));
  assert.ok(waiting.players.every(p=>p===null));
  assert.deepEqual(bodyRows(waiting),[]);
  assert.equal(waiting.duel,undefined);
  assert.ok([waiting.items,waiting.events,waiting.bullets,waiting.rockets].every(list=>!list.length));
  assert.equal(full.players[1].x,at.x);
  assert.ok(courtView(room, full, 1).players[1]);
  assert.equal(courtView({match:{competitive:false}},full,0),full);
  const tracks = new BodyTracks();
  tracks.snapshot(full,0);
  tracks.snapshot(view,0);
  assert.equal(tracks.track(1),undefined);
  assert.deepEqual(tracks.datagram(m.tick+1,bodyRows(full),0),[]);
  Object.assign(other,{x:-2,z:2});
  const retry = courtView(room,m.snapshot(),0);
  assert.equal(retry.players[1].x,-2);
  assert.equal(retry.events.find(e=>e.type==='launch').at,undefined);
  assert.ok(!JSON.stringify(retry.events).includes(String(at.x)));
  assert.ok(!retry.events.some(e=>e.type==='shot'));
});

test('corner lead at 30, 80 and 150 ms RTT stays bounded, including jitter and missing samples',()=>{
  for (const rtt of [30,80,150,5000]) {
    const {m,start} = court();
    start();
    const eye = m.seats[0].player, p = m.seats[1].player;
    m.seats[0].link = {rtt,jitter:12};
    m.setWalls([...m.walls,wall]);
    Object.assign(eye,{x:-3,z:3.75});
    Object.assign(p,{x:3,z:3.75});
    assert.equal(canSee(m,eye,p),false);
    eye.vz = p.vz = 6;
    assert.equal(canSee(m,eye,p),true,'about to emerge at '+rtt);
    eye.z = p.z = 1.5;
    eye.vz = p.vz = 100;
    assert.equal(canSee(m,eye,p),false,'far from corner at '+rtt);
    eye.vz = p.vz = 0;
    eye.z = p.z = 4.01;
    assert.equal(canSee(m,eye,p),true);
    eye.z = p.z = 0;
    eye.x = -.3;
    eye.vx = 60;
    assert.equal(canSee(m,eye,p),false,'no extrapolation through a wall');
  }
});

test('discarding distant walls gives the same visibility as testing every solid',()=>{
  const {m,start} = court();
  start();
  m.setWalls([...m.walls,wall]);
  const full = m.firstSurface.bind(m);
  const eye = m.seats[0].player, other = m.seats[1].player;
  m.firstSurface = (from,dir,distance,cover)=>{
    const selected = full(from,dir,distance,cover);
    assert.equal(selected,full(from,dir,distance));
    return selected;
  };
  for (let i=0;i<48;i++) {
    const angle = i*Math.PI/24;
    Object.assign(eye,{x:11*Math.sin(angle),z:11*Math.cos(angle),y:1.7,vx:4,vz:-2});
    Object.assign(other,{x:-eye.x,z:-eye.z,y:1.7+i%4,proneT:i%2,vx:0,vz:3});
    canSee(m,eye,other);
  }
});

test('visibility errors fail closed and pause verification',t=>{
  const {m,start,fair,room,scores} = court();
  start();
  t.mock.method(console,'warn',()=>{});
  m.firstSurface = ()=>NaN;
  const view = courtView(room,m.snapshot(),0);
  assert.equal(view.players[1],null);
  assert.equal(view.court.status,'practice');
  m.damage(1,1000,0);
  fair.step();
  assert.deepEqual(scores.standings('rocket'),[]);
  assert.equal(fair.paused,true);
});

const input = (seq, bowlTurn=0, fields={}) => ({seq,bowlTurn,yaw:90,pitch:0,fwd:0,right:0,buttons:0,...fields});
test('a late, duplicate or cross-turn action cannot fire, alter aim or buy extra movement',()=>{
  const {m,start,step} = court();
  const lane = new MovementInput(), s = m.seats[0];
  s.budget = 120;
  lane.receive(m,0,1,[input(1,0,{use:true})],'udp');
  start();
  assert.equal(s.budget,0);
  m.tick += SCHEME_LEAD;
  step();
  assert.equal(m.rockets.length,0);
  const fire = input(2, m.bowlTurn, {use:true,sight:{x:-14,y:2,z:-14}});
  lane.receive(m,0,1,[fire],'backup');
  lane.receive(m,0,1,[fire],false);
  assert.equal(s.queue[0].sight,undefined);
  step();
  assert.equal(m.rockets.length,1);
  assert.ok(m.rockets[0].dir.x>.9);
  assert.equal(s.ack,2);
  let seq = 3;
  for (let i=0;i<120;i++) {
    m.input(0, [input(seq++),input(seq++)]);
    step();
  }
  assert.equal(s.ack,122);
  assert.equal(s.moves,122);
  const idle = court();
  idle.m.input(0,[input(1)]);
  for (let i=0;i<2*HZ;i++) idle.step();
  assert.ok(idle.m.seats[0].budget<=12);
  idle.m.input(0,Array.from({length:12},(_,i)=>input(i+2)));
  idle.step();
  assert.equal(idle.m.seats[0].ack,4);
  const future = court();
  future.m.input(0,[input(1,1,{use:true})]);
  future.start();
  future.m.tick += SCHEME_LEAD;
  future.step();
  assert.equal(future.m.rockets.length,0);
  const gap = court(), delayed = new MovementInput();
  delayed.receive(gap.m,0,2,[input(2,1,{use:true})],'udp');
  gap.start();
  gap.m.tick += SCHEME_LEAD;
  delayed.receive(gap.m,0,2,[input(1,1)],'udp');
  gap.step(); gap.step();
  assert.equal(gap.m.seats[0].ack,2);
  assert.equal(gap.m.rockets.length,0);
});

async function until(check, description='server response') {
  const end = performance.now() + 4000;
  while (performance.now() < end) {
    const result = check();
    if (result) return result;
    await delay(5);
  }
  assert.fail('Timed out waiting for '+description);
}
async function listen(t, {persist=false,deaths,defaultBowlMode='open',enableRC=false,enableSideBowl=false}={}) {
  const sockets = [];
  const stateDir = persist ? await mkdtemp(join(tmpdir(),'rax-report-')) : undefined;
  const fetchHere = globalThis.fetch;
  t.mock.method(globalThis,'fetch',async (...args) => {
    if (String(args[0]).startsWith('http://127.0.0.1:')) return fetchHere(...args);
    return new Response('{}',{status:404});
  });
  const app = createRaxServer({guests:false, movementRTC:true, oneRoom:true, keeper:'host', defaultBowlMode, enableRC, enableSideBowl, listHandles:async()=>[],
    verifyIdentity:async token=>({sub:'test-account-'+token,handle:token}),
    resolveHandleColors:async()=>null, stateDir, deaths});
  app.clock.stepping(true);
  let closing;
  const stop = () => closing ??= app.close();
  t.after(async()=>{
    for (const socket of sockets) socket.terminate();
    await stop();
    if (stateDir) await rm(stateDir,{recursive:true,force:true});
  });
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const host = '127.0.0.1:'+app.server.address().port;
  async function open(query, handle) {
    const ws = new WebSocket('ws://'+host+'/play?'+query,
      handle ? {headers:{authorization:'Bearer '+handle}} : {});
    sockets.push(ws);
    ws.messages = [];
    ws.on('message',raw=>ws.messages.push(JSON.parse(raw)));
    ws.last = type => ws.messages.findLast(m=>m.type===type);
    ws.write = data=>ws.send(JSON.stringify(data));
    await once(ws,'open');
    return ws;
  }
  async function enter(name,room=STAGE,extra='') {
    const ws = await open('room='+room+'&protocol='+PROTOCOL+extra,name);
    await until(()=>ws.last('snapshot'));
    if (name) await until(()=>ws.last('presence')?.self?.handle===name,'identity');
    const role = ws.last('role') || ws.last('welcome');
    ws.epoch = role.movementEpoch;
    ws.seat = role.seat;
    ws.request = (type, fields={})=>ws.write({type,epoch:ws.epoch,in:room,...fields});
    return ws;
  }
  const step = async (n=1) => {
    await app.clock.step(n*1000/HZ+.001);
    await delay(10);
  };
  return {app,open,enter,step,stop,stateDir,base:'http://'+host,get:(path,options)=>fetch('http://'+host+path,options)};
}

test('signed court projects initial, reconnect, movement, rescue, and spectator frames before encoding',async t=>{
  const recorded = [];
  const deaths = {read:async()=>null, count:async handle=>recorded.push(handle)};
  const {app,open,enter,step,get} = await listen(t,{deaths});
  const a = await enter('rose'), b = await enter('ice');
  const court = app.rooms.get(STAGE), m = court.match;
  m.now = dry;
  assert.equal(a.seat,0);
  assert.equal(b.seat,1);
  for (const ws of [a,b]) place(m,ws.seat,'rocket');
  a.request('rocket-open',{bowlTurn:0,epoch:a.epoch-1});
  a.request('rocket-open',{bowlTurn:0,in:'lobby'});
  a.request('rocket-open');
  a.request('rocket-open',{bowlTurn:1});
  a.request('ping',{at:1});
  await until(()=>a.last('pong'));
  assert.equal(m.bowlScheme,null);
  a.request('rocket-open',{bowlTurn:0});
  b.request('rocket-open',{bowlTurn:0});
  await until(()=>court.fairPlay.live);
  m.setWalls([...m.walls,wall]);
  await step(6);
  const initial = await until(()=>a.last('snapshot')?.court?.status==='live' && a.last('snapshot'));
  assert.equal(initial.players[1],null);
  assert.equal(b.last('snapshot').players[0],null);
  assert.equal(initial.items.length,1);
  assert.ok(a.last('objects').objects.every(o=>o.x===0 && o.z===0));
  const watch = await enter(null,COMPETITIVE,'&watch=1');
  const trial = await enter(null,COMPETITIVE,'&trial=1&stay=1');
  const next = await enter('waiting');
  for (const ws of [watch,trial,next]) {
    assert.equal(ws.seat,-1);
    assert.ok(ws.last('snapshot').players.every(p=>!p));
    ws.request('guest-play');
    ws.request('take-body');
    ws.request('take-drone');
    ws.request('input',{commands:[input(1,1,{use:true})]});
    ws.request('say',{text:'/report private-test'});
    ws.request('debug-die');
  }
  a.request('movement-backup');
  const ticket = await until(()=>a.last('movement-ticket'));
  const backup = await open('movement=backup');
  backup.send(ticket.ticket);
  await until(()=>backup.messages.some(msg=>msg.ready===a.epoch));
  const client = [...court.sessions.values()].find(x=>x.seat===0).ws;
  const fast = [];
  const peer = {ready:()=>true,send:raw=>fast.push(JSON.parse(raw)),snapshot:raw=>fast.push(JSON.parse(raw)),close:()=>{}};
  client.movementPeer = peer;
  backup.write({type:'input',in:STAGE,epoch:a.epoch,seen:0,commands:[input(1,1)]});
  await until(()=>client.backupUntil);
  await step(3);
  const rescue = await until(()=>backup.messages.find(p=>p.players),'rescue');
  assert.equal(rescue.players[1],null);
  assert.deepEqual(rescue.bodies,[]);
  assert.ok(!fast.some(p=>p.bodies?.length || p.snapshot?.players[1]));
  assert.ok(!watch.messages.some(s=>s.type==='ball' || s.type==='said' || s.type==='beyond'));
  assert.equal(m.count,2);
  for (const path of ['/people','/geography','/map','/tapes']) {
    const reply = await get(path);
    assert.equal(reply.status,200,path);
    const body = await reply.text();
    assert.ok(!body.includes('"room":"competitive"'),path);
    assert.doesNotMatch(body,/\b(rose|ice|waiting)\b/,path);
  }
  const reconnect = await enter('rose');
  assert.equal(reconnect.seat,0);
  assert.ok(reconnect.messages.filter(s=>s.type==='snapshot').every(s=>!s.players[1]));
  assert.equal(court.fairPlay.live.id,initial.court.id);
  await step();
  assert.equal(reconnect.last('snapshot').players[1],null);
  assert.ok(!JSON.stringify(reconnect.messages).includes('test-account-'));
  m.setWalls(roofBoxes(STAGE_HALF, COMPETITIVE));
  await step();
  assert.ok(reconnect.last('snapshot').players[1]);
  assert.ok(watch.last('snapshot').players.every(p=>!p));
  m.tick += SCHEME_LEAD;
  m.damage(1,1000,0);
  await step();
  assert.equal(reconnect.last('snapshot').court.status,'verified');
  assert.equal(watch.last('snapshot').court.status,'verified');
  assert.ok(watch.last('snapshot').players[0]);
  reconnect.request('court-standings');
  assert.match((await until(()=>reconnect.last('court-reply'))).text,/Rocket Fight @rose 1/);
  assert.deepEqual(app.scores.standings('rocket'),[['@rose',1]]);
  assert.deepEqual(recorded,[]);
  assert.ok(!app.scores.rows().some(([,k,d])=>k || d));
  assert.ok(!a.messages.some(x=>x.type==='court-reply'));
  assert.ok(!a.messages.some(x=>x.type==='said'));
});

test('Origin and old competitive links share one Raxball, roster and protected spectator view',async t=>{
  const {app,enter,step} = await listen(t);
  const a = await enter('one'), b = await enter('two',COMPETITIVE), spectator = await enter(null,STAGE,'&watch=1');
  const room = app.rooms.get(STAGE), m = room.match;
  assert.equal(app.rooms.has(COMPETITIVE),false);
  assert.equal(m.count,2);
  m.now = dry;
  for (const ws of [a,b]) place(m,ws.seat,'soccer');
  const fast = [];
  for (const [ws, seat] of room.clients) ws.movementPeer = {
    ready:()=>true, send:raw=>fast.push([seat,JSON.parse(raw)]), close:()=>{},
  };
  b.request('soccer-open',{bowlTurn:0});
  await until(()=>room.fairPlay.live);
  a.request('say',{text:'/report this is never public'});
  spectator.request('soccer-open',{bowlTurn:1});
  await step(2);
  await until(()=>spectator.last('balls-away') && [a,b].every(ws=>
    ws.last('ball') && ws.last('snapshot')?.court?.status==='live'),'shared Raxball frames');
  assert.equal(m.bowlBall.panels.phase,'countdown');
  assert.equal(a.last('ball').panels.phase,'countdown');
  assert.equal(b.last('ball').panels.phase,'countdown');
  assert.ok(fast.some(([seat,p])=>seat===1 && p.ball));
  assert.ok(!fast.some(([seat])=>seat===-1));
  assert.equal(spectator.last('ball'),undefined);
  assert.ok(spectator.last('balls-away'));
  assert.ok(!spectator.last('said'));
  assert.equal(m.bowlTurn,1);
  assert.equal(m.bowlBall.panels.startedAt,0);
  assert.equal(a.last('snapshot').court.status,'live');
  assert.equal(b.last('snapshot').court.id,a.last('snapshot').court.id);
  b.terminate();
  await until(()=>m.count===1);
  await step();
  assert.ok(!m.bowlBall.active);
  assert.deepEqual(app.scores.standings('soccer'),[]);
  await until(()=>spectator.last('snapshot').court.status==='interrupted' &&
    spectator.last('ball')?.panels.phase==='ready','spectator release');
  assert.equal(spectator.last('snapshot').court.status,'interrupted');
  assert.equal(spectator.last('ball').panels.phase,'ready');
});

test('the review buffer only saves bounded gameplay, rejects impersonation and expires closed clips',async t=>{
  const dir = await mkdtemp(join(tmpdir(),'rax-review-'));
  const review = new CourtReview(dir,()=>false);
  t.after(async()=>{await review.close();await rm(dir,{recursive:true,force:true});});
  const {m,room,players,start,step} = court({review});
  const {id} = start();
  m.emit('say',{text:'private text',tape:'audio',seat:1});
  players[0].token='not-a-credential';
  for (let i=0;i<14*HZ;i++) step();
  assert.ok(review.clip.frames.length>100);
  assert.ok(review.clip.frames.length<=180);
  assert.ok(review.clip.frames[0].tick>=2*HZ);
  assert.equal(review.report(players[0],'another'),false);
  const spectator = joinPlayer(room,'visitor');
  assert.equal(review.report(spectator,id),false);
  assert.equal(review.report({...players[0]},id),false);
  await assert.rejects(readdir(review.directory),{code:'ENOENT'});
  assert.equal(await review.report(players[0],id),true);
  assert.equal(await review.report(players[0],id),false);
  assert.equal(await review.report(players[1],id),true);
  const path = join(review.directory,id+'.json');
  assert.deepEqual(await readdir(review.directory),[id+'.json']);
  assert.equal((await stat(review.directory)).mode & 0o777,0o700);
  assert.equal((await stat(path)).mode & 0o777,0o600);
  const clip = await readFile(path,'utf8');
  assert.doesNotMatch(clip,/private text|audio|not-a-credential|test-player|player0|visitor|token|commands|chat/);
  assert.equal(JSON.parse(clip).id,id);
  await utimes(path,1,1);
  await writeFile(join(review.directory,'unrelated'),'leave alone');
  await trimClips(review.directory);
  assert.deepEqual(await readdir(review.directory),['unrelated']);
});

test('reporting early cannot suppress a later report or the review of the finish',async t=>{
  const dir = await mkdtemp(join(tmpdir(),'rax-windows-'));
  const review = new CourtReview(dir,()=>true);
  t.after(async()=>{await review.close();await rm(dir,{recursive:true,force:true});});
  const {m,start,step,fair,players} = court({review});
  const {id} = start();
  step();
  const first = review.report(players[0],id);
  assert.equal(review.report(players[0],id),false);
  for (let i=0;i<13*HZ;i++) step();
  const second = review.report(players[1],id);
  m.tick++;
  m.emit('blast',{seat:0});
  m.damage(1,1000,0);
  fair.step();
  assert.deepEqual(await Promise.all([first,second,review.queue]),[true,true,true]);
  const clips = await Promise.all((await readdir(review.directory)).map(async name=>{
    const clip = JSON.parse(await readFile(join(review.directory,name),'utf8'));
    assert.equal(name,clip.id+'.json');
    assert.equal(clip.round,id);
    assert.ok(clip.frames.length<=180);
    return clip;
  }));
  clips.sort((a,b)=>a.frames.at(-1).tick-b.frames.at(-1).tick);
  assert.deepEqual(clips.map(clip=>clip.frames.at(-1).tick),[1,m.tick-1,m.tick]);
  assert.ok(clips[1].frames[0].tick>1);
  assert.equal(clips[2].result.status,'verified');
});

test('a private review can be read and resolved locally without changing standings',async t=>{
  const dir = await mkdtemp(join(tmpdir(),'rax-selected-'));
  const review = new CourtReview(dir,()=>true);
  t.after(async()=>{await review.close();await rm(dir,{recursive:true,force:true});});
  const {m,start,step,scores,fair} = court({review});
  const {id} = start();
  for (let i=0;i<4;i++) step();
  m.tick+=SCHEME_LEAD+1;
  m.emit('blast',{seat:0});
  m.damage(1,1000,0);
  fair.step();
  assert.ok(await review.queue);
  assert.equal(review.clip.frames.at(-1).tick,m.tick);
  assert.equal(fair.status.status,'verified');
  const tool = fileURLToPath(new URL('../bin/court-review.mjs',import.meta.url));
  const run = (...args)=>execFileSync(process.execPath,[tool,...args],{
    env:{RAX_STATE_DIR:dir},encoding:'utf8',stdio:'pipe',
  });
  assert.ok(run('list').includes(id));
  assert.throws(()=>run('resolve','../scores'));
  const text = run('show',id);
  assert.match(text,/Rocket Fight .* verified/);
  assert.match(text,/RTT .* jitter/);
  assert.match(text,/blast seat 0/);
  assert.doesNotMatch(text,/test-player|player0/);
  assert.ok(run('resolve',id).includes(id));
  assert.throws(()=>run('show',id));
  assert.match(run('list'),/No reviews/);
  assert.deepEqual(scores.standings('rocket'),[['@player0',1]]);
  for (let i=0;i<66;i++) await writeFile(join(review.directory,randomUUID()+'.json'),'{}');
  assert.equal((await trimClips(review.directory)).length,64);
  assert.equal((await readdir(review.directory)).length,64);
});

test('a reported or selected round cannot penalize a player or enter public tapes',async t=>{
  const {app,enter,step,get,stateDir:dir} = await listen(t,{persist:true});
  const a = await enter('rose'), b = await enter('ice');
  const watch = await enter(null,COMPETITIVE,'&watch=1');
  const {match:m,fairPlay:fair} = app.rooms.get(STAGE);
  m.now = dry;
  for (const ws of [a,b]) { place(m,ws.seat,'rocket'); ws.request('rocket-open',{bowlTurn:0}); }
  await until(()=>fair.live);
  const id = fair.live.id, file = id+'.json';
  await step(8);
  watch.request('court-report',{id});
  assert.match((await until(()=>watch.last('court-reply'))).text,/No eligible/);
  a.request('court-report',{id, text:'private note', winner:1});
  assert.match((await until(()=>a.last('court-reply'))).text,/private review/);
  assert.ok(!b.last('court-reply') && !b.last('said'));
  m.tick += SCHEME_LEAD;
  m.damage(1,1000,0);
  await step();
  assert.equal(fair.status.status,'verified');
  assert.equal(m.count,2);
  const path = join(dir,'court-review',file);
  assert.doesNotMatch(await readFile(path,'utf8'),/private note|rose|ice|test-account/);
  for (const route of ['/private/fair-play/select.mjs','/fair-play.mjs','/competitive-view.mjs','/court-review.mjs',
                       '/court-review/'+file,'/tapes/'+id]) {
    const res = await get(route);
    assert.equal(res.status,404,route);
  }
  assert.ok(!(await (await get('/tapes')).text()).includes(id));
});

test('turning off private recordings leaves the game and its result available',async t=>{
  const prior = process.env.RAX_COURT_REVIEW;
  process.env.RAX_COURT_REVIEW = '0';
  t.after(()=>{
    if (prior === undefined) delete process.env.RAX_COURT_REVIEW;
    else process.env.RAX_COURT_REVIEW = prior;
  });
  const {app,enter,step,stateDir} = await listen(t,{persist:true});
  const a = await enter('one'), b = await enter('two');
  const {match:m,fairPlay:fair} = app.rooms.get(STAGE);
  m.now = dry;
  for (const ws of [a,b]) { place(m,ws.seat,'rocket'); ws.request('rocket-open',{bowlTurn:0}); }
  await until(()=>fair.live);
  await step(5);
  assert.equal(a.last('snapshot').court.review,false);
  a.request('court-report',{id:fair.live.id});
  assert.match((await until(()=>a.last('court-reply'))).text,/unavailable/);
  m.tick += SCHEME_LEAD;
  m.damage(1,1000,0);
  await step();
  assert.equal(fair.status.status,'verified');
  await assert.rejects(readdir(join(stateDir,'court-review')),{code:'ENOENT'});
});

test('the keeper switches the occupied bowl in place and a cancelled round awards no win', async t=>{
  const {app,enter,step,stateDir,get,base} = await listen(t,{persist:true});
  const path = '/raxbowl/mode';
  const post = (mode,token='host',headers={}) => get(path,{method:'POST',body:JSON.stringify({mode}),
    headers:{...(token && {authorization:'Bearer '+token}), 'content-type':'application/json', ...headers}});
  const status = async () => (await get(path)).json();
  assert.deepEqual(await status(),{room:STAGE,mode:'open'});
  for (const token of [null,'other']) assert.equal((await post('focused-bowl',token)).status,403);
  assert.equal((await post('focused-bowl','host',{origin:base})).status,403);
  assert.equal((await post('invalid')).status,400);
  assert.equal((await status()).mode,'open');
  const a = await enter('rose',STAGE), b = await enter('ice',COMPETITIVE);
  const room = app.rooms.get(STAGE), m = room.match;
  m.now = dry;
  for (const ws of [a,b]) {
    place(m,ws.seat,'saber');
    ws.request('saber-open',{bowlTurn:m.bowlTurn});
  }
  await until(()=>room.fairPlay.live);
  const third = await enter('sun','focused-bowl');
  assert.equal((await status()).mode,'open');
  assert.equal(third.seat,-1);
  const visit = m.seats[a.seat], turn = m.bowlTurn, tick = m.tick, {x,z} = visit.player;
  const run = mode => promisify(execFile)(process.execPath,
    [fileURLToPath(new URL('../bin/bowl.mjs',import.meta.url)),mode],
    {env:{...process.env,RAX_URL:base,AC_TOKEN:'host'}});
  assert.equal((await run('focused-bowl')).stdout.trim(),STAGE+' focused-bowl');
  await until(()=>[a,b,third].every(ws=>ws.last('snapshot')?.bowlMode==='focused-bowl'));
  assert.equal(m.seats[a.seat],visit);
  assert.deepEqual([visit.player.x,visit.player.z],[x,z]);
  assert.equal(m.tick,tick);
  assert.equal(m.bowlTurn,turn+1);
  assert.equal(m.count,3);
  assert.equal(room.match.competitive,false);
  assert.equal(room.fairPlay.live,null);
  assert.equal(room.fairPlay.status.status,'interrupted');
  assert.equal(m.bowlScheme,null);
  assert.deepEqual(app.scores.standings('saber'),[]);
  assert.equal((await post('focused-bowl')).status,200);
  assert.equal(m.bowlTurn,turn+1);
  assert.equal(JSON.parse(await readFile(join(stateDir,'objects.json'),'utf8')).bowlMode,'focused-bowl');
  a.request('saber-open',{bowlTurn:m.bowlTurn});
  a.request('tower-station',{station:'ac'});
  a.request('piano-voice',{voice:8});
  a.request('drone-training',{action:'start',bowlTurn:m.bowlTurn});
  a.request('input',{commands:[input(1,m.bowlTurn,{use:true,bike:true,fwd:1})]});
  a.request('ping',{at:122});
  await until(()=>a.last('pong'));
  await step(3);
  assert.equal(visit.ack,1);
  assert.deepEqual(room.tapeBalls,[]);
  assert.equal(m.bowlScheme,null);
  assert.equal(m.training,null);
  const saved = JSON.parse(await readFile(join(stateDir,'objects.json'),'utf8'));
  assert.equal(saved.poolStation,undefined);
  assert.equal(saved.pianoVoice,undefined);
  assert.equal((await run('status')).stdout.trim(),STAGE+' focused-bowl');
  assert.equal((await run('open')).stdout.trim(),STAGE+' open');
  await until(()=>!a.last('snapshot').bowlMode);
  assert.equal(m.bowlTurn,turn+2);
  assert.equal(m.seats[a.seat],visit);
  assert.equal(m.count,3);
  assert.equal(room.fairPlay.status.official,true);
  // Three players can keep playing. This roster cannot claim a two-player win.
  place(m,a.seat,'obby');
  a.request('obby-open',{bowlTurn:m.bowlTurn});
  await until(()=>m.obby);
  assert.equal(room.fairPlay.status.status,'practice');
  assert.equal(room.fairPlay.live,null);
});

test('the same two visits can reopen, play and stop every competitive game', async t=>{
  const {app,enter,get,step} = await listen(t,{defaultBowlMode:'focused-bowl'});
  const set = async mode => {
    const res = await get('/raxbowl/mode',{method:'POST',headers:{authorization:'Bearer host'},
      body:JSON.stringify({mode})});
    assert.equal(res.status,200,JSON.stringify(await res.json()));
  };
  const a = await enter('rose'), b = await enter('ice',COMPETITIVE);
  const room = app.rooms.get(STAGE), m = room.match;
  m.now = dry;
  const seats = m.seats.slice(0,2);
  assert.equal(a.last('snapshot').bowlMode,'focused-bowl');
  assert.equal(b.last('snapshot').bowlMode,'focused-bowl');
  assert.equal(a.last('snapshot').rc,undefined);
  assert.equal(a.last('snapshot').trampBowl,undefined);
  for (const game of Object.keys(games)) {
    await set('open');
    const open = m.snapshot();
    assert.equal(open.bowlMode,undefined);
    assert.equal(open.rc,undefined);
    assert.equal(open.trampBowl,undefined);
    assert.equal(m.remoteControl(a.seat,'take',0,m.bowlTurn),false);
    const turn = m.bowlTurn;
    for (const ws of [a,b]) place(m,ws.seat,game);
    a.request(game+'-open',{bowlTurn:turn});
    if (game==='saber' || game==='rocket') b.request(game+'-open',{bowlTurn:turn});
    await until(()=>room.fairPlay.live?.game===game,game);
    await step();
    assert.equal(room.fairPlay.status.status,'live');
    await set('focused-bowl');
    await step();
    assert.equal(m.bowlScheme,null);
    assert.equal(m.bowlBall.active,false);
    assert.equal(room.fairPlay.live,null);
    assert.deepEqual(app.scores.standings(game),[]);
    assert.deepEqual(m.snapshot().items,[]);
    for (const i of [0,1]) assert.equal(m.seats[i],seats[i]);
  }
});

test('a holiday lasts its hours, gives the bowl back to the mode before it, and takes snowballs from a live page',async t=>{
  const {app,enter,step,get,stateDir}=await listen(t,{persist:true});
  const set=body=>get('/raxbowl/mode',{method:'POST',headers:{authorization:'Bearer host','content-type':'application/json'},body:JSON.stringify(body)});
  const a=await enter('rose',STAGE), m=app.rooms.get(STAGE).match;
  for (const hours of [0,-1,400,'2']) assert.equal((await set({mode:'holiday',hours})).status,400);
  assert.equal((await set({mode:'focused-bowl'})).status,200);
  const long=await (await set({mode:'holiday'})).json();
  assert.ok(Math.abs(long.until-Date.now()-48*3600e3)<5000);
  assert.equal(JSON.parse(await readFile(join(stateDir,'objects.json'),'utf8')).bowlHoliday.then,'focused-bowl');
  await until(()=>a.last('snapshot')?.bowlMode==='holiday');
  delete m.seats[a.seat].player.skyEntry; delete m.seats[a.seat].entryUntil;
  Object.assign(m.seats[a.seat].player,{x:0,y:1.7,z:4,vx:0,vy:0,vz:0,onGround:true});
  a.request('input',{commands:[input(1,m.bowlTurn,{snow:true,use:true,bike:true})]});
  a.request('ping',{at:7});
  await until(()=>a.last('pong'));
  await step(2);
  assert.ok(m.seats[a.seat].snowball);
  assert.equal(m.bowlScheme,'snowball');
  // Extending a holiday keeps the mode under it. The end comes by itself.
  assert.equal((await set({mode:'holiday',hours:.4/3600})).status,200);
  await until(()=>m.focusedBowl===true && m.snowFight===null);
  const now=await (await get('/raxbowl/mode')).json();
  assert.deepEqual(now,{room:STAGE,mode:'focused-bowl'});
  assert.equal(JSON.parse(await readFile(join(stateDir,'objects.json'),'utf8')).bowlHoliday,undefined);
});

test('a fresh Origin opens normally and preserves a deliberate choice of focus on restart', async t=>{
  const stateDir = await mkdtemp(join(tmpdir(),'rax-default-'));
  const previous = process.env.RAX_BOWL_MODE;
  t.after(async()=>{
    if (previous === undefined) delete process.env.RAX_BOWL_MODE;
    else process.env.RAX_BOWL_MODE = previous;
    await rm(stateDir,{recursive:true,force:true});
  });
  const start = async (directory = stateDir) => {
    const app = createRaxHomeServer({stateDir:directory,keeper:'host',listHandles:async()=>[],
      verifyIdentity:async token=>({sub:'test-'+token,handle:token})});
    await app.ready;
    app.server.listen(0,'127.0.0.1');
    await once(app.server,'listening');
    const url = 'http://127.0.0.1:'+app.server.address().port+'/raxbowl/mode';
    return {app, mode:async options=>(await (await fetch(url,options)).json()).mode};
  };
  process.env.RAX_BOWL_MODE = 'focused-bowl';
  const configured = await start(join(stateDir,'configured'));
  try { assert.equal(await configured.mode(),'focused-bowl'); }
  finally { await configured.app.close(); }
  delete process.env.RAX_BOWL_MODE;
  const first = await start();
  try {
    assert.equal(await first.mode(),'open');
    assert.equal(await first.mode({method:'POST',headers:{authorization:'Bearer host'},
      body:JSON.stringify({mode:'focused-bowl'})}),'focused-bowl');
  } finally { await first.app.close(); }
  const next = await start();
  try { assert.equal(await next.mode(),'focused-bowl'); }
  finally { await next.app.close(); }
});

test('focused-bowl persists with no room open and through a process restart',async t=>{
  const {get,stateDir,stop} = await listen(t,{persist:true});
  const path='/raxbowl/mode';
  const result = await get(path,{method:'POST',headers:{authorization:'Bearer host'},
    body:JSON.stringify({mode:'focused-bowl'})});
  assert.equal(result.status,200);
  await stop();
  const next = createRaxServer({stateDir,guests:true,listHandles:async()=>[]});
  await next.ready;
  next.server.listen(0,'127.0.0.1');
  await once(next.server,'listening');
  const host='127.0.0.1:'+next.server.address().port;
  const ws=new WebSocket('ws://'+host+'/play?room='+COMPETITIVE+'&protocol='+PROTOCOL);
  try {
    const messages=[];
    ws.on('message',raw=>messages.push(JSON.parse(raw)));
    const first=await until(()=>messages.find(d=>d.type==='snapshot'));
    assert.equal(first.bowlMode,'focused-bowl');
    assert.deepEqual(first.items,[]);
    assert.equal(next.rooms.size,1);
    assert.equal(next.rooms.get(STAGE).match.focusedBowl,true);
    assert.equal((await (await fetch('http://'+host+path)).json()).mode,'focused-bowl');
  } finally {
    ws.terminate();
    await next.close();
  }
});

test('only the keeper clears the surface, archives it, and delivers one wipe to current seats',async t=>{
  const {app,enter,step,stateDir,base,get}=await listen(t,{persist:true,defaultBowlMode:'focused-bowl'});
  const a=await enter('rose'), b=await enter('ice');
  const room=app.rooms.get(STAGE), m=room.match;
  m.now=dry;
  const map=m.bowlPaint, old=m.seats[a.seat], turn=m.bowlTurn;
  map.line({x:0,z:0},{x:1,z:1},.45,0xe2f607,255);
  const count=map.tiles.size;
  assert.ok(count>0);
  await step(6);
  await until(()=>[a,b].every(ws=>ws.last('bowl-paint')?.tiles.length));
  const path='/raxbowl/clear-paint', history='/raxbowl/history';
  const post=(action='clear-paint',token='host',headers={})=>get(path,{method:'POST',
    headers:{authorization:'Bearer '+token,'content-type':'application/json',...headers},body:JSON.stringify({action})});
  const auth={headers:{authorization:'Bearer host'}};
  assert.equal((await post(undefined,'other')).status,403);
  assert.equal((await post(undefined,'host',{origin:base})).status,403);
  assert.equal((await post('open')).status,400);
  assert.equal((await get(history)).status,403);
  assert.equal(map.tiles.size,count);
  const result=await post();
  assert.equal(result.status,200);
  assert.deepEqual(await result.json(),{room:STAGE,mode:'focused-bowl',cleared:count,remaining:0});
  assert.equal(m.bowlTurn,turn);
  assert.equal(old,m.seats[a.seat]);
  assert.equal(map.tiles.size,0);
  await step(9);
  await until(()=>[a,b].every(ws=>ws.last('bowl-paint')?.clearAt));
  const reset=a.last('bowl-paint');
  assert.equal(reset.clearAt,b.last('bowl-paint').clearAt);
  assert.equal(reset.reset,true);
  assert.deepEqual(reset.tiles,[]);
  const c=await enter('third');
  await step(6);
  await until(()=>c.last('bowl-paint'));
  assert.equal(c.last('bowl-paint').clearAt,undefined);
  assert.deepEqual(c.last('bowl-paint').tiles,[]);
  const {frames}=await (await get(history,auth)).json();
  assert.deepEqual(frames.slice(-2).map(s=>s.slice(14)),['before.webp','clear.webp']);
  assert.equal((await get(history+'/'+frames[0])).status,403);
  assert.equal((await get(history+'/objects.json',auth)).status,404);
  const frame=await get(history+'/'+frames[0],auth);
  assert.equal(frame.headers.get('content-type'),'image/webp');
  assert.equal(Buffer.from(await frame.arrayBuffer()).subarray(8,12).toString(),'WEBP');
  const {gunzipSync}=await import('node:zlib');
  assert.deepEqual(JSON.parse(gunzipSync(await readFile(join(stateDir,'bowl-paint-v2.json.gz')))),[]);
  const folder=join(stateDir,'bowl-paint-history','originals'), [original]=await readdir(folder);
  assert.equal(JSON.parse(gunzipSync(await readFile(join(folder,original)))).length,count);
  assert.equal((await (await post()).json()).cleared,0);
  assert.deepEqual((await (await get(history,auth)).json()).frames,frames);
});

test('bowl visitors place shared KidLisp screens from their body without a builder or re-enabling paint',async t=>{
  const {app,enter,step}=await listen(t,{persist:true,defaultBowlMode:'focused-bowl'});
  const a=await enter('rose'), b=await enter('ice'), m=app.rooms.get(STAGE).match;
  const p=m.seats[a.seat].player;
  Object.assign(p,{x:0,y:4.4,z:-6,swimming:true,skyEntry:false,onGround:false});
  a.request('screen',{code:'berz',x:140,z:140,yaw:0});
  const screen=await until(()=>b.last('objects')?.screens?.find(s=>s.code==='berz'),'public screen');
  assert.equal(screen.x,0);
  assert.equal(screen.z,-2.5);
  assert.ok(screen.fades>Date.now());
  assert.ok(screen.fades<=Date.now()+61_000);
  a.request('paint',{i:1,j:1,c:0xffffff});
  await until(()=>a.last('build-result')?.error);
  assert.equal(m.bowlPaint.tiles.size,0);
  a.request('screen',{code:'bad/name',yaw:90});
  a.request('screen',{code:'roz',yaw:180});
  await until(()=>b.last('objects')?.screens?.some(s=>s.code==='roz'));
  assert.ok(!b.last('objects').screens.some(s=>s.code==='bad/name'));
  await step(3);
  assert.equal(m.focusedBowl,true);
  assert.deepEqual(m.snapshot().items,[]);
});

test('one hand per remote across players, back, drop, disconnect and live mode changes',async t=>{
  const {app,enter,step,get}=await listen(t,{persist:true,enableRC:true,enableSideBowl:true});
  const a=await enter('rose'), b=await enter('ice'), room=app.rooms.get(STAGE), m=room.match;
  const {voyage}=await import('../bowl-ship.mjs');
  const {unpackCar,rcSurface}=await import('../rc-cars.mjs');
  m.now=()=>dry()+90_000;
  const course=voyage(m.now()/1000);
  const car=m.rc.cars[0];
  const here={x:car.rx,y:rcSurface(course,car.rx,car.rz)+CFG.eyeHeight,z:car.rz,
    yaw:0,skyEntry:false,vx:0,vy:0,vz:0,swimming:false,onGround:true};
  const seat=m.seats[a.seat], other=m.seats[b.seat], turn=m.bowlTurn;
  const control=(ws,action,fields={})=>ws.request('rc-control',{action,id:0,bowlTurn:turn,...fields});
  Object.assign(seat.player,here);
  Object.assign(other.player,here);
  control(a,'take',{epoch:a.epoch+1});
  control(a,'take',{bowlTurn:turn-1});
  control(a,'take',{id:4});
  control(a,'drive');
  await step();
  assert.equal(car.owner,-1);
  control(a,'take');
  await until(()=>seat.player.remote===0);
  control(b,'take');
  control(b,'drive');
  await step(5);
  assert.equal(car.owner,a.seat);
  assert.equal(other.player.remote,undefined);
  assert.ok(!seat.player.rcDrive);
  const sent=unpackCar(b.last('snapshot').rc.cars[0],0);
  assert.equal(sent.owner,a.seat);
  control(a,'drive');
  await until(()=>seat.player.rcDrive);
  const start=car.x;
  for (let i=0;i<24;i++) {
    m.input(a.seat,[{seq:i+1,fwd:1,right:0,buttons:2,yaw:0,pitch:0,rcDrive:true,bowlTurn:turn}]);
    await step();
  }
  assert.ok(car.x>start+1);
  assert.ok(car.charge<1);
  assert.ok(Math.hypot(seat.player.x-here.x,seat.player.z-here.z)<1);
  control(a,'back');
  await until(()=>!seat.player.rcDrive);
  assert.equal(seat.player.remote,0);
  control(a,'drop');
  await until(()=>car.owner===-1);
  assert.equal(seat.player.remote,undefined);
  Object.assign(other.player,{...here,x:car.rx,z:car.rz});
  control(b,'take');
  await until(()=>car.owner===b.seat);
  b.terminate();
  await until(()=>car.owner===-1,'park or departure releases immediately');
  Object.assign(seat.player,{...here,x:car.rx,z:car.rz});
  control(a,'take');
  await until(()=>car.owner===a.seat);
  const change=async mode=>{
    const result=await get('/raxbowl/mode',{method:'POST',headers:{authorization:'Bearer host'},body:JSON.stringify({mode})});
    assert.equal(result.status,200);
    await step(3);
    await until(()=>(a.last('snapshot')?.bowlMode ?? 'open')===mode);
  };
  await change('focused-bowl');
  assert.equal(car.owner,-1);
  assert.equal(seat.player.remote,undefined);
  assert.equal(a.last('snapshot').rc,undefined);
  assert.equal(a.last('snapshot').trampBowl,undefined);
  control(a,'take',{bowlTurn:m.bowlTurn});
  await step(3);
  assert.equal(seat.player.remote,undefined);
  await change('open');
  assert.equal(a.last('snapshot').rc.cars.length,1);
  assert.ok(a.last('snapshot').trampBowl);
  const fresh=m.rc.cars[0];
  assert.notEqual(fresh,car);
  Object.assign(seat.player,here);
  control(a,'take');
  await step();
  assert.equal(fresh.owner,-1,'a late press cannot take the new remote');
  control(a,'take',{bowlTurn:m.bowlTurn});
  await until(()=>fresh.owner===a.seat);
  control(a,'drive',{bowlTurn:m.bowlTurn});
  await until(()=>seat.player.rcDrive);
  await change('focused-bowl');
  assert.equal(fresh.owner,-1);
  assert.equal(seat.player.remote,undefined);
  assert.equal(seat.player.rcDrive,undefined);
  assert.equal(a.last('snapshot').rc,undefined);
});

test('an official open RC lap survives a restart, keeps wins and appears in /standings',async t=>{
  const {app,enter,stateDir}=await listen(t,{persist:true,enableRC:true});
  const ws=await enter('rose'), room=app.rooms.get(STAGE), m=room.match;
  const p=m.seats[ws.seat], car=m.rc.cars[0];
  const {voyage}=await import('../bowl-ship.mjs');
  m.now=()=>dry()+90_000;
  const owner=rejoinKey(room.sessions.get([...room.clients.keys()][0]));
  assert.equal(room.fairPlay.official,true);
  const y=(await import('../rc-cars.mjs')).rcSurface(voyage(m.now()/1000),car.rx,car.rz);
  Object.assign(p.player,{x:car.rx,z:car.rz,y:y+CFG.eyeHeight,skyEntry:false,swimming:false,onGround:true});
  for(const action of ['take','drive']) assert.ok(m.remoteControl(ws.seat,action,0,m.bowlTurn));
  for(let i=1;i<1200 && !car.laps;i++) {
    const target=Math.atan2(car.x,car.z)-Math.PI/2-.33+.3*(9-Math.hypot(car.x,car.z));
    const turn=Math.atan2(Math.sin(car.yaw-target),Math.cos(car.yaw-target));
    m.rc.apply(p,{fwd:.66,right:Math.max(-1,Math.min(1,2.65*turn))},i);
    m.rc.step(m.seats,i,voyage(m.now()/1000+i/60),m.onLap);
  }
  assert.equal(car.laps,1);
  assert.deepEqual(app.scores.fastest(),[['@rose',car.last]]);
  room.fairPlay.pause();
  m.onLap(ws.seat,1);
  assert.deepEqual(app.scores.fastest(),[['@rose',car.last]]);
  assert.equal(app.scores.recordLap(owner,'rose',car.last+1),false);
  assert.ok(app.scores.recordWins({id:randomUUID(),game:'rocket',start:1,end:121,rules:RULES},[{handle:'rose',id:owner}]));
  ws.request('court-standings');
  assert.match((await until(()=>ws.last('court-reply'))).text,/RC @rose [\d.]+s .*Rocket Fight @rose 1/);
  await app.scores.save();
  const saved=new ScoreStore(stateDir);
  try {
    await saved.load();
    assert.deepEqual(saved.fastest(),[['@rose',car.last]]);
    assert.deepEqual(saved.standings('rocket'),[['@rose',1]]);
  } finally { await saved.close(); }
});

test('bowl creations are visible at the waterline and cannot become a weapon or a target',async()=>{
  const {Builders}=await import('../builders.mjs');
  const {ObjectStore}=await import('../object-store.mjs');
  const {voyage,bowlBuildHeight}=await import('../bowl-ship.mjs');
  const store=new ObjectStore();
  store.data.bowlMode='focused-bowl';
  const at=Date.UTC(2026,11,13)+30_000;
  const match={now:()=>at,focusedBowl:true,seats:[]};
  const builders=new Builders({store,rooms:new Map([[STAGE,{match}]])});
  const shape={name:'pistol',boxes:[{x:0,y:.5,z:0,w:1,h:1,d:1,color:0x33ee00}]};
  for (const [x,z] of [[0,0],[18,0],[2,4]]) {
    const job={owner:'one',objectId:'art'+x,x,z,baseVersion:-1,prompt:'a pistol',room:STAGE,bowlBuild:true};
    builders.place(job,shape);
    assert.ok(Math.hypot(job.x,job.z)>=1.7 && Math.hypot(job.x,job.z)<=12.8);
    await store.commit(job,shape,()=>builders.place(job,shape));
    const o=store.get(STAGE,job.objectId);
    assert.equal(o.y,bowlBuildHeight(voyage(at/1000,true),o.x,o.z));
    assert.ok(o.y >= bowlHeight(o.x,o.z,STAGE_HALF) && o.y > 0);
    assert.equal(o.item,null);
    assert.equal(o.target,false);
    assert.ok(o.bowlBuild);
  }
  store.data.bowlMode='open';
  assert.equal(store.objects(STAGE).filter(o=>o.bowlBuild).length,3);
  builders.close();
});
