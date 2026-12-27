import test from 'node:test';
import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';
import { once } from 'node:events';
import { mkdtemp, readFile, rm, stat, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';

// Same bowl geometry and equipment as a release.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { createRaxServer } = await import('../server.mjs');
const { STAGE, HZ, CFG, PROTOCOL, MAX_PLAYERS } = await import('../world.mjs');
const { Room } = await import('../room.mjs');
const { LEDGES } = await import('../bop.mjs');
const { Obby, stonesFor, STONES, WING_POP_TICKS, stoneAt, riseTick, RISE_MS } = await import('../obby.mjs');
const { HATCHES } = await import('../heads-round.mjs');
const { SchemeHandoff, playingScheme } = await import('../scheme-handoff.mjs');
const { rackApproach, isLauncher } = await import('../raxette.mjs');
const { strikeFlower, plantFlower } = await import('../freaky-flower.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

async function temporary(t) {
  const dir = await mkdtemp(join(tmpdir(),'rax-handoff-'));
  t.after(() => rm(dir,{recursive:true,force:true}));
  return dir;
}

async function until(test) {
  for (let n=0;n<400;n++) {
    if (test()) return;
    await delay(10);
  }
  assert.fail('Timed out waiting for '+test);
}

async function stage(t, guests = false, verifyIdentity = async token=>({sub:'account/'+token,handle:token})) {
  const stateDir = await mkdtemp(join(tmpdir(),'rax-scheme-'));
  let app;
  t.after(async () => { await app?.close(); await rm(stateDir, {recursive:true, force:true}); });
  async function start() {
    app = createRaxServer({stateDir, guests, oneRoom:true, listHandles:async()=>[],
      resolveHandleColors:async()=>null,verifyIdentity});
    await app.ready;
    app.clock.stepping(true);
    app.server.listen(0,'127.0.0.1');
    await once(app.server,'listening');
  }
  const room = () => app.rooms.get(STAGE);
  const address = () => '127.0.0.1:' + app.server.address().port;
  const active = async () => (await (await fetch('http://'+address()+'/release-window')).json()).active;
  async function enter(name, {drone = false, token} = {}) {
    const ws = new WebSocket('ws://'+address()+'/play?room='+STAGE+'&protocol='+PROTOCOL+
      (name ? '&account=1' : '') + (drone ? '&drone=1' : ''));
    const messages = [];
    ws.on('message', raw=>messages.push(JSON.parse(raw)));
    await once(ws,'open');
    ws.send(JSON.stringify(name ? {type:'account',accessToken:name,seat:0,score:9999} :
      {type:'identity',token,owner:'invented',seat:0}));
    await until(()=>messages.some(m=>name ? m.type==='presence' && m.self?.handle===name : m.type==='identity'));
    const identity = messages.find(m=>m.type==='identity');
    const member = [...room().sessions.values()].find(m=>name ? m.handle===name && m.drone===drone : m.owner===identity.owner);
    return {messages, ws, member, token:identity?.token};
  }
  await start();
  async function restart() {
    await app.announceShutdown(10);
    await app.close();
    await start();
  }
  return {room, enter, restart, active, step:()=>app.clock.step(17)};
}

const flowerProgress = player => player.messages.findLast(m=>m.type==='flower-progress')?.progress;
const atStone = {x:0,y:CFG.eyeHeight,z:-10.05,onGround:true,skyEntry:false};
function hit(m, owner, flowerPart) {
  m.hitFlower({flowerPart,id:'flower:'+flowerPart},{x:0,y:1,z:5,owner},{x:0,y:0,z:1});
}

test('private flower records follow actual fighters through losses, co-op wins and restarts', async t => {
  const {room,enter,restart,step} = await stage(t);
  const a=await enter('alpha'), b=await enter('bravo'), c=await enter('charlie');
  const m=room().match;
  for (const p of [a,b,c]) Object.assign(m.seats[p.member.seat].player,atStone);
  const empty={fought:[],beaten:[]};
  for (const p of [a,b,c]) assert.deepEqual(flowerProgress(p),empty);
  c.ws.send(JSON.stringify({type:'flower-progress',handle:'alpha',progress:{fought:[1],beaten:[1]}}));
  m.flowerRandom=()=>.999999;
  assert.ok(m.pressFlower(a.member.seat));
  assert.equal(m.flower.number,128);
  assert.equal(m.flowerPlayers().length,3);
  hit(m,b.member.seat,3); // The face is still protected.
  await until(()=>flowerProgress(a)?.fought.length===1);
  assert.deepEqual(flowerProgress(a),{fought:[128],beaten:[]});
  assert.deepEqual(flowerProgress(b),empty);
  m.clearFlower();
  m.flowerRandom=()=>0;
  assert.ok(m.pressFlower(a.member.seat));
  assert.equal(m.flower.number,1);
  hit(m,b.member.seat,0);
  const late=await enter('delta');
  Object.assign(m.seats[late.member.seat].player,atStone);
  assert.ok(m.pressFlower(late.member.seat));
  m.useItem(m.seats[late.member.seat],{drop:true});
  m.flower.hp=[0,0,0,0,1];
  hit(m,a.member.seat,4);
  assert.deepEqual(m.flower.clearedBy,[a.member.seat,b.member.seat]);
  await until(()=>flowerProgress(b)?.beaten.length && flowerProgress(late)?.fought.length);
  const expected=[{fought:[1,128],beaten:[1]},{fought:[1],beaten:[1]},empty,{fought:[1],beaten:[]}];
  assert.deepEqual([a,b,c,late].map(flowerProgress),expected);
  assert.equal(c.messages.filter(m=>m.type==='flower-progress').length,1);
  assert.doesNotMatch(JSON.stringify(m.snapshot()),/flowerFought|flowerProgress|beaten|account\//);
  assert.doesNotMatch(JSON.stringify(c.messages.filter(m=>m.type==='presence')),/flowerFought|flowerProgress|beaten/);
  m.tick+=4*HZ;
  m.step();
  await restart();
  const joined=[];
  for (const name of ['alpha','bravo','charlie','delta']) joined.push(await enter(name));
  await step();
  assert.deepEqual(joined.map(flowerProgress),expected);
  const next=room().match;
  next.flowerRandom=()=>.999999;
  Object.assign(next.seats[joined[0].member.seat].player,atStone);
  assert.ok(next.pressFlower(joined[0].member.seat));
  assert.equal(next.flower.number,127,'the opener has fought both 128 and 1');
  next.clearFlower();
  Object.assign(next.seats[joined[1].member.seat].player,atStone);
  assert.ok(next.pressFlower(joined[1].member.seat));
  assert.equal(next.flower.number,128,'a teammate can still draw their own missing 128');
});

test('the collection stays with the verified account across a rename and never follows a guest or reused handle', async t => {
  let renamed=false;
  const {room,enter,restart,step}=await stage(t,true,async handle=>({
    handle,sub:handle==='alpha' && renamed ? 'new-owner' : 'first-owner'
  }));
  const before=await enter('alpha'), guest=await enter();
  const m=room().match;
  m.flowerRandom=()=>0;
  for (const p of [guest,before]) Object.assign(m.seats[p.member.seat].player,atStone);
  assert.ok(m.pressFlower(guest.member.seat));
  m.flower.hp=[0,0,0,0,1];
  hit(m,before.member.seat,4);
  await until(()=>flowerProgress(before)?.beaten.length);
  assert.deepEqual(flowerProgress(before),{fought:[1],beaten:[1]});
  assert.equal(flowerProgress(guest),undefined);
  m.clearFlower();
  renamed=true;
  await restart();
  const same=await enter('bravo'), other=await enter('alpha');
  await step();
  assert.deepEqual(flowerProgress(same),{fought:[1],beaten:[1]});
  assert.deepEqual(flowerProgress(other),{fought:[],beaten:[]});
});

test('a restart while a defeated flower falls preserves the win and the next draw', async t => {
  const {room,enter,restart,active,step} = await stage(t);
  await enter('alpha');
  const m = room().match;
  const stone = {x:0,y:CFG.eyeHeight,z:-10.05,onGround:true,skyEntry:false};
  Object.assign(m.seats[0].player,stone);
  m.flowerRandom=()=>0;
  assert.ok(m.pressFlower(0));
  m.flower.hp=[0,0,0,0,1];
  m.hitFlower({flowerPart:4,id:'flower:stem'},{x:0,y:1,z:5,owner:0},{x:0,y:0,z:1});
  assert.equal(await active(),false);
  await restart();
  await enter('alpha');
  await step();
  const restored = room().match;
  assert.deepEqual(restored.flower?.clearedBy,[0]);
  assert.equal(restored.held(0),null);
  restored.tick+=4*HZ;
  restored.step();
  assert.equal(restored.flower,null);
  restored.flowerRandom=()=>0;
  Object.assign(restored.seats[0].player,stone);
  assert.ok(restored.pressFlower(0));
  assert.equal(restored.flower.number,2);
});

test('a real server update keeps the flower fight, clock, hits and loadout in reverse arrival order', async t => {
  const {room,enter,restart,active,step} = await stage(t);
  const a = await enter('alpha'), b = await enter('bravo');
  const m = room().match;
  m.tick = 6*HZ;
  for (const s of m.seats.filter(Boolean)) Object.assign(s.player,{x:0,y:CFG.eyeHeight,z:-10.05,onGround:true});
  m.washAshore(32);
  const can = m.waveItems[0].id;
  m.items.get(can).holder = b.member.seat;
  m.flowerRandom=()=>6.5/128;
  assert.ok(m.pressFlower(a.member.seat));
  const flower = m.flower = strikeFlower(plantFlower(5,7),0,6);
  m.seats[0].player.health = 62;
  m.seats[0].kills = 4;
  m.seats[0].queue.push({seq:98, use:true});
  m.held(0).ammo = 7;
  assert.equal(await active(),true);
  await restart();
  assert.equal(a.messages.find(m=>m.type==='restart').keepingGame,true);
  assert.equal(await active(),true,'the reconnect gap is not a free reload window');
  const second = await enter('bravo');
  room().match.waveDeliveries = true; // This fixture restores a stowed spray can.
  await step();
  assert.equal(second.member.seat,-1);
  assert.ok(room().handoff);
  const first = await enter('alpha');
  const ticks = await step();
  await until(()=>first.messages.some(m=>m.type==='scheme-resumed'));
  const restored = room().match;
  assert.equal(first.member.seat,0);
  assert.equal(second.member.seat,1);
  assert.equal(first.messages.find(m=>m.type==='scheme-resumed').tick,6*HZ);
  assert.equal(restored.tick,6*HZ+ticks);
  assert.equal(restored.flower.number,7);
  assert.deepEqual(restored.flower.hp,flower.hp);
  assert.equal(restored.flowerPlayers().length,2);
  assert.equal(restored.seats[0].kills,4);
  assert.equal(restored.seats[0].player.health,62);
  assert.equal(restored.held(0).ammo,7);
  assert.equal(restored.seats[0].ack,0);
  assert.deepEqual(restored.seats[0].queue,[]);
  assert.equal(restored.seats[1].flowerStowed, restored.items.get(can));
  restored.flower.hp=[0,0,0,0,1];
  hit(restored,1,4);
  await until(()=>flowerProgress(first)?.beaten.length && flowerProgress(second)?.beaten.length);
  for (const p of [first,second]) assert.deepEqual(flowerProgress(p),{fought:[7],beaten:[7]});
  restored.clearFlower();
  assert.equal(restored.held(1).id,can);
  assert.equal(await active(),false);
});

for (const returning of [true,false]) test('the saber reservation '+(returning ? 'survives with its owner' : 'expires without its owner'), async t => {
  const {room,enter,restart,step,active} = await stage(t);
  await enter('alpha');
  await enter('bravo');
  const m = room().match;
  m.tick = HZ;
  Object.assign(m.seats[0].player,{...rackApproach(0),y:CFG.eyeHeight,onGround:true,skyEntry:false});
  assert.ok(m.pressStone('saber',0,0));
  const holders = m.duel.holders.slice();
  m.tick += HZ;
  assert.equal(await active(),true);
  await restart();
  await enter('bravo');
  if (returning) await enter('alpha');
  else room().handoff.until = 0;
  await step();
  const n = room().match;
  assert.equal(n.bowlScheme, returning ? 'saber' : null);
  assert.equal(await active(),returning);
  assert.equal(n.duel.startedAt,null);
  assert.equal(n.duel.lastAction,returning ? HZ : null);
  if (returning) assert.deepEqual(n.duel.holders,holders);
});

for (const both of [true,false]) test('Raxette after a server update with '+(both ? 'both fighters' : 'one fighter'), async t => {
  const {room,enter,restart,step,active} = await stage(t);
  await enter('alpha');
  await enter('bravo');
  const m = room().match;
  m.tick = 6*HZ;
  for (const i of [0,1]) {
    Object.assign(m.seats[i].player,{...rackApproach(i),y:CFG.eyeHeight,onGround:true,skyEntry:false});
    assert.ok(m.duel.take(m,i));
    assert.equal(await active(),true, 'the first saber reserves the court');
  }
  m.tick += 5*HZ;
  m.seats[0].player.health = 68;
  m.duel.moves[1] = {name:'thrust',at:m.tick-2};
  const before = m.duel.snapshot();
  await restart();
  if (both) await enter('bravo');
  await enter('alpha');
  if (!both) room().handoff.until = 0;
  await step();
  const next = room().match;
  assert.equal(next.seats[0].player.health,68);
  assert.equal(await active(),both);
  if (both) {
    assert.deepEqual(next.duel.snapshot(),before);
    assert.equal(next.held(0).id,'saber-rose');
    assert.equal(next.held(1).id,'saber-ice');
  } else {
    assert.equal(next.duel.snapshot(),null);
    assert.equal(next.held(0),null);
  }
});

test('a verified Rocket Fight in Origin cannot restart as an unowned public round', async t => {
  const {room,enter,restart,step,active} = await stage(t);
  await enter('alpha');
  await enter('bravo');
  const m = room().match;
  for (const i of [0,1]) {
    Object.assign(m.seats[i].player,{...rackApproach(i,'rocket'),y:CFG.eyeHeight,onGround:true,skyEntry:false});
    assert.ok(m.pressStone('rocket',i,0));
  }
  assert.equal(room().fairPlay.status.status,'live');
  await restart();
  await enter('alpha');
  await enter('bravo');
  await step();
  assert.ok(!room().handoff);
  assert.equal(room().match.bowlScheme,null);
  assert.equal(room().fairPlay.live,null);
  assert.ok(!room().match.rockets.length);
  assert.equal(await active(),false);
});

for (const [title,solo,resume] of [
  ['keeps solo practice and cooldown',true,true],
  ['keeps the duel and cooldown',false,true],
  ['expires with the missing fighter',false,false],
]) test('a rocket in flight '+title, async t => {
  // Unverified practice can be resumed. A ranked duel ends at restart.
  const {room,enter,restart,step,active} = await stage(t, true);
  await enter('alpha');
  if (!solo) await enter('bravo');
  const m = room().match;
  m.tick = HZ;
  for (const i of solo ? [0] : [0,1]) {
    Object.assign(m.seats[i].player,{...rackApproach(i,'rocket'),y:CFG.eyeHeight,onGround:true,skyEntry:false});
    assert.ok(m.pressStone('rocket',i,0));
  }
  m.tick += 4*HZ;
  Object.assign(m.seats[0].player,{x:0,z:-6,yaw:0,pitch:0});
  m.useItem(m.seats[0],{use:true});
  assert.equal(m.rockets.length,1);
  const {id,ammo,ready,issuedAt}=m.held(0);
  await restart();
  if (resume && !solo) await enter('bravo');
  await enter('alpha');
  if (!resume) room().handoff.until = 0;
  await step();
  const next = room().match;
  assert.equal(await active(),resume);
  if (resume) {
    assert.equal(next.bowlScheme,'rocket');
    assert.equal(next.held(0).id,id);
    assert.equal(next.held(0).ammo,ammo);
    assert.equal(next.held(0).ready,ready);
    assert.equal(next.held(0).issuedAt,issuedAt);
    assert.equal(next.duel.startedAt==null,solo);
    assert.equal(isLauncher(next.held(1)?.id),!solo);
    assert.equal(next.rockets[0]?.owner,0);
    assert.ok(next.liveLauncher(next.rockets[0]));
  } else {
    assert.equal(next.duel.snapshot(),null);
    assert.equal(next.held(0),null);
    assert.equal(next.rockets.length,0);
    assert.ok(![...next.items.keys()].some(isLauncher));
  }
});

test('only returning borrowers keep their Flower weapons and stowed items', async t => {
  const {room,enter,restart,step} = await stage(t);
  await enter('first');
  await enter('missing');
  const m = room().match;
  m.tick = 300;
  for (const s of m.seats.filter(Boolean)) Object.assign(s.player,{x:0,y:CFG.eyeHeight,z:-10.05,onGround:true});
  m.washAshore(32);
  const can = m.waveItems[0].id;
  m.items.get(can).holder = 1;
  assert.ok(m.pressFlower(0));
  const missingWeapon = m.held(1).id;
  await restart();
  const first = await enter('first');
  const visitor = await enter('visitor');
  const camera = await enter('watcher',{drone:true});
  room().match.waveDeliveries = true;
  await step();
  assert.equal(first.member.seat,-1);
  room().handoff.until = 0;
  await step();
  await until(()=>camera.messages.some(m=>m.type==='scheme-ready'));
  assert.ok(!visitor.messages.some(m=>m.type==='scheme-resumed'));
  assert.equal(visitor.member.seat,1);
  const next = room().match;
  assert.equal(next.held(1),null);
  assert.equal(next.items.has(missingWeapon),false);
  assert.ok(!next.items.get(can).awayUntil);
  assert.equal(next.flowerPlayers().length,1);
});

test('a verified guest can resume but an invented owner cannot take the run',async t=>{
  const {room,enter,restart,step} = await stage(t,true);
  const returning = await enter();
  const m = room().match;
  m.obby = new Obby(m.tick);
  m.seats[returning.member.seat].player.health = 56;
  await restart();
  const stranger = await enter(undefined,{token:'invented'});
  await step();
  assert.equal(stranger.member.seat,-1);
  const owner = await enter(undefined,{token:returning.token});
  await step();
  assert.equal(room().match.seats[owner.member.seat].player.health,56);
  assert.equal(room().match.seats[stranger.member.seat].player.health,100);
});

test('the Obby rise stays on its original ticks and rejoins the music grid after a pause',()=>{
  const original = new Obby(17,1710000000123);
  const saved = original.snapshot([]);
  const game = Obby.restore(saved,[],4350);
  assert.equal(riseTick(game,4),riseTick(original,4));
  assert.equal(game.delay,original.delay);
  assert.ok(Math.abs(game.riseAt-original.riseAt-4350) <= RISE_MS/2+1);
  assert.equal(Math.round(Math.round(game.riseAt/RISE_MS)*RISE_MS),game.riseAt);
  assert.equal(Obby.restore(new Obby(1).snapshot([]),[],4350).riseAt,undefined);
});

test('an older overlapping save restores the climber and scores, with the ball safely in the hatch', async t => {
  const {room,enter,restart,active,step} = await stage(t);
  await enter('alpha');
  const m = room().match;
  m.tick = 340;
  const s = m.seats[0];
  m.bowlBall.restore({...m.bowlBall.checkpoint(),phase:'play',opening:1,startedAt:40,age:110,
    ball:{x:0,y:4,z:0,vx:.5,vy:0,vz:0},scores:[[0,2]],bops:[[0,3]],lastTouch:0});
  // Rejoin on the same dry deck, independent of the host's live tide.
  m.now=()=>Date.UTC(2026,11,13);
  m.obby = new Obby(2,m.now());
  m.paintFlights.push({tick:410,ink:3,seed:11,point:{x:1,y:0,z:-2},distance:2});
  const {x,y,z} = stoneAt(STONES[3],m.obby,m.tick);
  Object.assign(s.player,{x,y:y+CFG.eyeHeight,z,onGround:true,skyEntry:false});
  m.obby.steps.set(s,{n:4,landed:322,strength:.46});
  m.obby.scores.set(s,0b1001);
  m.obby.visited=0b1101;
  m.obby.step(m);
  const spring=m.obby.springs[4];
  m.obby.winner = s;
  m.obby.summitAt = 337;
  assert.equal(await active(),true);
  await restart();
  await enter('alpha');
  room().match.now=m.now;
  await step();
  const n = room().match;
  assert.equal(n.obby.winner,n.seats[0]);
  assert.deepEqual(n.obby.steps.get(n.seats[0]),{n:4,landed:322,strength:.46,air:false});
  assert.equal(n.obby.startedAt,2);
  assert.equal(n.obby.visited,0b1101,'the wall keeps earlier landings too');
  assert.deepEqual(n.obby.snapshot(n.seats).scores,[[0,0b1001]],'personal landings stay separate from the wall');
  assert.deepEqual(n.obby.springs[4],spring,'a server change keeps the pad in motion');
  assert.equal(riseTick(n.obby,4),riseTick(m.obby,4));
  assert.deepEqual(n.paintFlights,m.paintFlights);
  assert.equal(n.bowlScheme,'obby');
  assert.equal(n.bowlBall.panels.phase,'ready');
  assert.equal(n.bowlBall.active,false);
  assert.deepEqual(n.bowlBall.panels.scores,[[0,2]]);
  assert.deepEqual(n.bowlBall.panels.bops,[[0,3]]);
  n.leave(0);
  n.join();
  assert.equal(n.obby.snapshot(n.seats).scores,undefined);
});

for (const paused of [false,true])
test(`Raxball restores scores, last touch and clock ${paused ? 'without old' : 'with its'} wave pickups`, async t => {
  const {room,enter,restart,step} = await stage(t);
  await enter('alpha');
  const m = room().match;
  m.tick = 340;
  m.now=()=>Date.UTC(2026,11,13);
  m.waveDeliveries = true;
  m.washAshore(0);
  m.random = () => 0;
  m.washWrist(10);
  assert.ok(m.items.has('bowl-wrist') && m.skim && m.bikes.length && m.waveItems.length);
  m.bikes[0].rider = 0;
  Object.assign(m.seats[0].player,{bike:true,monowheel:{type:'skateboard',speed:0}});
  m.bowlBall.restore({...m.bowlBall.checkpoint(),phase:'play',opening:1,startedAt:40,age:110,
    ball:{x:0,y:4,z:0,vx:.5,vy:0,vz:0},scores:[[0,2]],bops:[[0,3]],lastTouch:0});
  await restart();
  await enter('alpha');
  const n = room().match;
  n.now=m.now;
  if (paused) n.waveDeliveries = false;
  await step();
  assert.equal(n.bowlScheme,'soccer');
  if (paused) {
    assert.deepEqual(n.snapshot().items,[]);
    assert.deepEqual(n.bikes,[]);
    assert.ok(!n.seats[0].player.bike && !n.seats[0].player.monowheel);
    assert.ok(!n.backwash && !n.waveItems?.length);
  } else {
    assert.equal(n.waveItems.filter(o=>o.item==='spraypaint').length,3);
    assert.ok(n.waveItems.every(o=>n.items.has(o.id)));
    assert.equal(n.bikes.find(b=>b.washed && b.rider===0)?.id,'skateboard-wave-0');
    assert.equal(n.seats[0].player.monowheel?.type,'skateboard');
  }
  assert.equal(n.bowlBall.panels.phase,'play');
  assert.equal(n.bowlBall.panels.startedAt,40);
  assert.equal(n.bowlBall.panels.lastTouch,0);
  assert.deepEqual(n.bowlBall.panels.scores,[[0,2]]);
  assert.deepEqual(n.bowlBall.panels.bops,[[0,3]]);
  n.leave(0);
  n.join();
  assert.equal(n.bowlBall.panels.scores,undefined);
  assert.equal(n.bowlBall.panels.lastTouch,null);
});

test('with deliveries paused, a flooded restart drops old wave skims but keeps a player-launched board', async t => {
  const {room,enter,restart,step} = await stage(t);
  const flooded = () => Date.UTC(2026,11,13) + 20000;
  await enter('alpha');
  const m = room().match;
  m.now = flooded;
  m.obby = new Obby(0);
  m.washAshore(1);
  const seat = m.seats[0];
  Object.assign(seat.player,{x:2,y:3.03,z:0,skyEntry:false,onGround:false,boat:true});
  seat.skimId = m.skim.id;
  m.looseSkims.push({...m.skim,id:'skimboard-wave-0',x:-4,z:0},
    {...m.skim,id:'skimboard-ride-1',x:-7,z:0});
  m.skim = null;
  await restart();
  await enter('alpha');
  const next = room().match;
  next.now = flooded;
  next.waveDeliveries = false;
  await step();
  assert.ok(!next.seats[0].player.boat && !next.seats[0].skimId);
  assert.deepEqual(next.snapshot().items.map(it=>it.id),['skimboard-ride-1']);
});

for (const swimming of [false,true])
test(`a restart keeps the same quest drop in the opening and after pickup ${swimming ? 'in water' : 'on land'}`,async t=>{
  const {room,enter,restart,step}=await stage(t);
  // Keep the tide the same across both restarts. A swimmer's y is at the
  // surface, while a standing player's y is an eye height above the drop.
  const now=()=>Date.UTC(2026,11,13)+(swimming ? 20000 : 0);
  async function joinBowl() {
    await enter('alpha');
    room().match.now=now;
  }
  await joinBowl();
  const m=room().match, top=STONES.at(-1);
  m.tick=6*HZ;
  m.obby=new Obby(0);
  Object.assign(m.seats[0].player,{x:top.x,y:top.y+CFG.eyeHeight,z:top.z,onGround:true,skyEntry:false});
  m.step();
  assert.equal(m.loot.length,0);
  m.tick=m.obby.until-1;
  m.step();
  const [{id}]=m.loot;
  const popAt=m.tick;
  for (let i=0;i<40;i++) m.step();
  await restart();
  await joinBowl();
  await step();
  const n=room().match;
  assert.equal(n.items.get(id).popAt,popAt);
  assert.equal(n.bowlScheme,'obby');
  assert.ok(playingScheme(n));
  while(n.tick<=popAt+WING_POP_TICKS) n.step();
  const bag=n.items.get(id);
  assert.equal(bag.wearer,-1);
  assert.equal(n.bowlScheme,null);
  const player=n.seats[0].player;
  assert.equal(!!player.swimming,swimming);
  Object.assign(player,{x:bag.x,y:bag.y+(swimming ? .5 : CFG.eyeHeight),z:bag.z});
  assert.equal(n.takeWings(0),true);
  assert.equal(n.worn(0,'wings').id,id);
  assert.ok(!n.obby);
  assert.equal(playingScheme(n),false,'wearing the prize keeps the refresh window open');
  await restart();
  await joinBowl();
  await step();
  const next=room().match;
  assert.equal(next.loot.length,1);
  assert.equal(next.worn(0,'wings').id,id);
  assert.ok(next.seats[0].player.wings>0);
});

test('a restart brings a rider from the old offshore route onto the same fixed step',async t=>{
  const {room,enter,restart,step}=await stage(t);
  await enter('alpha');
  const m=room().match;
  m.tick=8*HZ;
  m.obby=new Obby(0,m.now(),'fire');
  const n=18, {x,y,z}=stonesFor(m.obby)[n-1];
  Object.assign(m.seats[0].player,{x:221,y:12,z:101,onGround:true,skyEntry:false,
    obbyRide:[n,0,10,0,0,221,101,0],fireLift:{n,pilot:0}});
  const snap=m.obby.snapshot(m.seats);
  m.obby.snapshot=()=>({...snap,seaAt:m.now()/1000,lifts:{[n]:{n,pilot:0}},steps:[[0,n,m.tick]]});
  await restart();
  await enter('alpha');
  await step();
  const match=room().match, p=match.seats[0].player;
  assert.deepEqual([p.x,p.y,p.z],[x,y+CFG.eyeHeight,z]);
  assert.deepEqual(p.obbyRide,[n,0]);
  assert.equal(p.fireLift,undefined);
  assert.equal(match.obby.snapshot(match.seats).lifts,undefined);
  assert.equal(match.obby.steps.get(match.seats[0]).n,n);
});

test('a restart at the Campfire summit keeps the climber on the last pad with one lit torch',async t=>{
  const {room,enter,restart,step}=await stage(t);
  const now=()=>Date.UTC(2026,11,13);
  await enter('alpha');
  const m=room().match;
  m.now=now;
  m.tick=7*HZ;
  m.obby=new Obby(0,now(),'fire');
  const end=stoneAt(stonesFor(m.obby).at(-1),m.obby,m.tick);
  Object.assign(m.seats[0].player,{x:end.x,y:end.y+CFG.eyeHeight,z:end.z,onGround:true,skyEntry:false});
  m.step();
  const id=m.held(0).id, won=m.obby.summitAt;
  for (let t=0;t<HZ;t++) m.step();
  await restart();
  await enter('alpha');
  const n=room().match;
  n.now=now;
  await step();
  assert.equal(n.obby.summitAt,won);
  assert.equal(n.seats[0].player.obbyRide[0],32);
  assert.equal(n.held(0).id,id);
  assert.equal(n.held(0).kind,'torch');
  const {x,y,z}=n.seats[0].player;
  assert.deepEqual([x,y,z],[end.x,end.y+CFG.eyeHeight,end.z]);
  while(n.obby) n.step();
  assert.equal(n.loot.length,1);
  assert.equal(n.held(0).id,id);
});

test('a trainer keeps its goal, hits and weapon but follows the new connection',async t=>{
  const {room,enter,restart,step} = await stage(t);
  const one = await enter('pilot');
  const m = room().match;
  m.washedWrist = {id:'bowl-wrist',item:'wrist',x:0,z:0};
  m.setObjects(m.tapeObjects);
  m.items.get('bowl-wrist').wearer = 0;
  assert.ok(m.startTraining(0,{goal:5,weapon:'Pistol'},'Old drone'));
  m.training.kills = 3;
  m.training.phase = 'attack';
  m.items.get('training-loan-pistol').holder = 0;
  one.ws.send(JSON.stringify({type:'take-drone'}));
  await until(()=>room().parked.has('pilot'));
  await restart();
  await restart();
  const pilot = await enter('pilot',{drone:true});
  await step();
  const n = room().match;
  await until(()=>pilot.messages.some(m=>m.type==='scheme-resumed'));
  assert.equal(pilot.member.seat,-1);
  assert.equal(room().parked.get('pilot').seat,0);
  assert.ok(Number.isFinite(room().parked.get('pilot').lastInputAt));
  assert.equal(n.stageScheme,'drone-training');
  assert.equal(n.training.eye,pilot.member.eye);
  assert.notEqual(n.training.eye,one.messages.find(m=>m.type==='welcome').eye);
  assert.equal(n.training.kills,3);
  assert.equal(n.training.goal,5);
  assert.equal(n.held(0).id,'training-loan-pistol');
  assert.ok(n.hasWrist(0));
  pilot.ws.send(JSON.stringify({type:'take-body'}));
  await until(()=>pilot.member.seat===0);
  assert.equal(n.training.kills,3);
});

test('a Pop worn in a legacy game save belongs to its buyer after the game ends',async t=>{
  const {room,enter,restart,step}=await stage(t);
  const first=await enter('pilot');
  room().match.setStageScheme('flying-heads');
  room().match.seats[first.member.seat].pop=true;
  await restart();
  const resumed=await enter('pilot');
  await step();
  assert.ok(room().match.seats[resumed.member.seat].pop);
  resumed.ws.close(1000,'left');
  await until(()=>!room()?.sessions.has(resumed.member.ws));
  const next=await enter('pilot');
  assert.ok(room().match.seats[next.member.seat].pop);
});

test('a restart keeps the Flying Heads reels, borrowed gun and six refilling wall hatches',async t=>{
  const {room,enter,restart,step} = await stage(t);
  await enter('pilot');
  const m=room().match, {x,z}=HATCHES[0];
  Object.assign(m.seats[0].player,{x:x*.8,z:z*.8,y:CFG.eyeHeight,skyEntry:false,onGround:true,alive:true});
  assert.ok(m.pressStone('flying-heads',0,0));
  for(let i=0;i<HZ;i++) m.step();
  m.reachForItem(m.seats[0],true);
  for(let i=0;i<28;i++) m.step();
  const gun=m.held(0), round=m.headsRound;
  assert.ok(gun && round);
  await restart();
  await enter('pilot');
  await step();
  const n=room().match;
  assert.deepEqual(n.headsRound,round);
  assert.equal(n.held(0)?.id,gun.id);
  // The refill waits .35 s, then slides for .8 s.
  for(let i=0;i<Math.ceil(HZ*1.2);i++) n.step();
  const hatches=n.snapshot().items.filter(it=>it.onHatch && !it.away && it.rack==null);
  assert.equal(hatches.length,HATCHES.length);
  assert.equal(new Set(hatches.map(it=>it.stageSlot)).size,HATCHES.length);
  assert.ok(!hatches.some(it=>it.id===gun.id));
});

test('the wave, its countdown and living heads remain on the same simulation clock',async t=>{
  const {room,enter,restart,step} = await stage(t);
  await enter('pilot');
  const m = room().match;
  m.setStageScheme('flying-heads');
  m.tick = m.openingWaveAt;
  m.stepHeads();
  assert.equal(m.wave,1);
  const ids = m.heads.map(h=>h.id);
  assert.ok(ids.length);
  m.stageChanged([5]);
  const gun = [...m.items.values()].find(it=>it.stageSlot===5 && !it.awayUntil);
  assert.ok(gun);
  gun.holder=0;
  gun.ammo=2;
  const left = m.headsOwed, at=m.headAt;
  await restart();
  await enter('pilot');
  await step();
  const n = room().match;
  assert.equal(n.stageScheme,'flying-heads');
  assert.equal(n.wave,1);
  assert.deepEqual(n.heads.map(h=>h.id),ids);
  assert.equal(n.headsOwed,left);
  assert.equal(n.headAt,at);
  assert.equal(n.held(0).id,gun.id);
  assert.equal(n.held(0).ammo,2);
});

function arena() {
  const room = new Room(()=>{}, {guests:false});
  room.key='botbop';
  room.match.setArena(LEDGES);
  return room;
}
function visit(room,account,handle=account) {
  const r = room.add({},true);
  Object.assign(r,{accountId:account,handle,signedIn:true,ready:true,token:'secret_token'});
  room.assign(handle);
  return r;
}

test('a restart strips parked and ridden cabins before the first snapshot', async t => {
  const dir = await temporary(t), old = arena();
  const rider = visit(old,'pilot').seat;
  const p = old.match.seats[rider].player;
  Object.assign(p, {bike:true, bikeTurn:90, bikeSpinLeft:45});
  const pose = {x:p.x,y:p.y,z:p.z,yaw:p.yaw,vy:0,lidAt:-999};
  old.match.bikes.push({...pose,id:'bike-1',rider}, {...pose,id:'bike-@pilot',rider:-1});
  await new SchemeHandoff(dir).save([[old.key,old]]);
  const next = arena(), resume = new SchemeHandoff(dir);
  resume.open(next);
  assert.ok(resume.claim(visit(next,'pilot')));
  assert.equal(resume.waiting(next),false);
  const first = next.match.snapshot();
  assert.equal(first.bikes,undefined);
  assert.ok(!first.players[rider].bike && !first.players[rider].bikeTurn && !first.players[rider].bikeSpinLeft);
  next.match.step();
  assert.deepEqual(next.match.bikes,[]);
});

test('an unclaimed seat times out without giving the next person its combo or accepting a matching handle',async t=>{
  const dir = await temporary(t);
  let at=20000;
  const room=arena(), before=new SchemeHandoff(dir,()=>at);
  visit(room,'one-private','oldname');
  visit(room,'two-private','othername');
  Object.assign(room.match.seats[0],{bops:5,combo:2,pending:3,pop:true,sunglasses:'yellow',tees:['cheese','lenko'],tee:'lenko'});
  room.match.seats[1].bops=77;
  room.match.drones[0].alive=false;
  room.match.drones[0].backAt=600;
  room.match.tick=500;
  await before.save([[room.key,room]]);
  const file=join(dir,'scheme-handoff.json');
  assert.equal((await stat(file)).mode & 0o777,0o600);
  assert.doesNotMatch(await readFile(file,'utf8'),/oldname|othername|private|secret_token|queue|accessToken/);
  const next=arena(), resume=new SchemeHandoff(dir,()=>at);
  assert.ok(resume.pending());
  assert.equal(new SchemeHandoff(dir).pending(),false);
  resume.open(next);
  const stranger=visit(next,'different','othername');
  assert.equal(resume.claim(stranger),false);
  const owner=visit(next,'one-private','changedname');
  assert.ok(resume.claim(owner));
  assert.ok(resume.waiting(next));
  at+=8100;
  assert.equal(resume.waiting(next),false);
  assert.equal(owner.seat,0);
  assert.equal(stranger.seat,1);
  assert.deepEqual(next.match.snapshot().combos[0],[2,3]);
  assert.equal(next.match.seats[0].bops,5);
  assert.ok(next.match.seats[0].pop);
  assert.equal(next.match.seats[0].sunglasses,'yellow');
  assert.deepEqual([next.match.seats[0].tee,next.match.seats[0].tees],['lenko',['cheese','lenko']]);
  assert.equal(next.match.seats[1].sunglasses,undefined);
  assert.ok(!next.match.seats[1].pop);
  assert.equal(next.match.seats[1].bops,undefined);
  assert.equal(next.match.drones[0].backAt,600);
  assert.equal(next.match.tick,500);
  assert.ok(playingScheme(next.match));
});

test('a full room keeps a verified returning seat even when the other screens arrived first',async t=>{
  const dir=await temporary(t), room=arena();
  visit(room,'returning');
  room.match.seats[0].bops=6;
  await new SchemeHandoff(dir).save([[room.key,room]]);
  const next=arena(), resume=new SchemeHandoff(dir), sent=[];
  next.send=(ws,message)=>sent.push([ws,message.type]);
  resume.open(next);
  const others=Array.from({length:MAX_PLAYERS},(_,i)=>visit(next,'new'+i));
  const player=visit(next,'returning');
  assert.ok(resume.claim(player));
  assert.equal(resume.waiting(next),false);
  next.assign();
  assert.equal(player.seat,0);
  assert.equal(next.match.seats[0].bops,6);
  assert.equal(others.at(-1).seat,-1);
  assert.ok(others.every(m=>m.seat!==0));
  assert.deepEqual(sent.filter(([,type])=>type==='scheme-resumed'),[[player.ws,'scheme-resumed']]);
});

test('a previous format or a malformed roster cannot hold a room open even with an intact checksum',async t=>{
  const dir=await temporary(t), room=arena();
  visit(room,'one');
  visit(room,'two');
  await new SchemeHandoff(dir).save([[room.key,room]]);
  const file=join(dir,'scheme-handoff.json'), saved=(await readFile(file,'utf8')).slice(65);
  for (const edit of [
    data=>data.format='older',
    (_,run)=>run.players[0].seat=MAX_PLAYERS,
    (_,run)=>run.players[1].id=run.players[0].id,
    (_,run)=>delete run.items,
    (_,run)=>run.obby={},
    (_,run)=>run.round.tick=null,
  ]) {
    const data=JSON.parse(saved);
    edit(data,data.rooms[0][1]);
    const text=JSON.stringify(data);
    await writeFile(file,createHash('sha256').update(text).digest('hex')+'\n'+text);
    assert.equal(new SchemeHandoff(dir).pending(),false);
  }
});

test('stale, corrupt and missing handoffs leave the ordinary spawn intact',async t=>{
  const dir=await temporary(t), room=arena();
  visit(room,'one');
  await new SchemeHandoff(dir,()=>50000).save([[room.key,room]]);
  const stale=new SchemeHandoff(dir,()=>120000);
  assert.equal(stale.pending(),false);
  await writeFile(join(dir,'scheme-handoff.json'),'{');
  assert.equal(new SchemeHandoff(dir).pending(),false);
  const plain=arena();
  new SchemeHandoff(null).open(plain);
  assert.equal(visit(plain,'one').seat,0);
});
