import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, readFile, rm, stat, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { RejoinPositions } from '../rejoin.mjs';

// Exercise the shipped bowl, including its sky entry, bank, rail and deck.
const runner = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { createRaxServer } = await import('../server.mjs');
const { CFG, MAX_PLAYERS, PROTOCOL, STAGE, STAGE_HALF, eyeHeightOf, roofBoxes } = await import('../world.mjs');
const { WALK } = await import('../bowl-walk.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');
if (runner !== undefined) process.env.NODE_TEST_CONTEXT = runner;

function bowl() {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  m.setStageScheme('practice');
  return m;
}
const bank = {x:11.7, y:CFG.eyeHeight + bowlHeight(11.7,0,STAGE_HALF), z:0, yaw:41, pitch:-18};
const walk = {x:0, y:CFG.eyeHeight + WALK.y, z:-15.4, yaw:139, pitch:9};
const eye = ({x,y,z,yaw,pitch}) => ({x,y,z,yaw,pitch});
function place(s, pose) {
  Object.assign(s.player, pose, {onGround:true, score:5, health:9, vx:2, vz:1});
  delete s.player.skyEntry;
  delete s.entryUntil;
}

test('reset keeps living eyes and stance, with a fresh life, score and command queue', () => {
  const m = bowl(), one = m.seats[m.join()], two = m.seats[m.join()], dead = m.seats[m.join()];
  place(one, bank);
  place(two, {...walk, z:CFG.playerRadius - WALK.railAt});
  Object.assign(two.player, {sitting:true, crouchT:1});
  two.player.y = WALK.y + eyeHeightOf(two.player);
  const sitting = eye(two.player);
  place(dead, walk);
  dead.player.alive = false;
  one.queue.push({seq:3,buttons:1});
  m.reset();
  assert.deepEqual(eye(one.player), bank);
  assert.deepEqual(eye(two.player), sitting);
  assert.equal(two.player.sitting, true);
  assert.deepEqual(eye(dead.player), eye(m.fresh(2)));
  assert.deepEqual([one.player.life,one.player.score,one.player.health,one.player.vx,one.player.vz], [2,0,100,0,0]);
  assert.equal(one.ack,3);
  assert.deepEqual(one.queue,[]);
});

test('a missing stone settles to the floor, a cut, wall or invalid pose keeps the fresh spawn', () => {
  const m = bowl(), s = m.seats[m.join(true)];
  const high = {...bank, y:12.3, onGround:true};
  const box = {type:'box',xMin:11,xMax:12,yMin:0,yMax:high.y-CFG.eyeHeight,zMin:-1,zMax:1};
  const roof = m.walls;
  m.setWalls([...roof,{...box,platform:true}]);
  assert.equal(m.restorePose(s,high),true);
  assert.equal(s.player.y,high.y);
  m.setWalls(roof);
  assert.equal(m.restorePose(s,high),true);
  assert.deepEqual(eye(s.player),bank);
  assert.equal(m.restorePose(s,{...high,onGround:false}),true);
  assert.equal(s.player.y,high.y);
  assert.equal(s.player.vy,0);
  const fresh = m.seats[m.join(true)], before = {...fresh.player};
  m.setWalls([...roof,box]);
  assert.equal(m.restorePose(fresh,bank),false);
  m.setWalls(roof);
  m.cutsNow = [{...box, id:'test', at:0}];
  assert.equal(m.restorePose(fresh,bank),false);
  m.cutsNow = [];
  for (const bad of [{x:NaN},{pitch:Infinity},{x:30},{y:-50},{x:WALK.railAt,y:walk.y}])
    assert.equal(m.restorePose(fresh,{...bank,...bad}),false);
  assert.deepEqual(fresh.player,before);
  for (const bad of [{alive:false},{skyEntry:true},{fell:true},{sinkPitch:0},{midlife:true}])
    assert.equal(m.returnPose({...s.player,...bad}),null);
  for (const mode of ['arena','training','waves']) {
    m[mode] = true;
    assert.equal(m.returnPose(s.player),null);
    assert.equal(m.restorePose(fresh,bank),false);
    m[mode] = null;
  }
});

async function directory(t) {
  const path = await mkdtemp(join(tmpdir(),'rax-rejoin-'));
  t.after(() => rm(path,{recursive:true,force:true}));
  return path;
}
test('a position is bound to one verified subject, room and ten-minute return window', async t => {
  const dir = await directory(t), match = bowl(), seat = match.join();
  let at = 800000;
  const now = () => at, positions = new RejoinPositions(dir, now);
  const member = {accountId:'private-account', handle:'mock', room:{key:STAGE,match}, seat};
  const s = match.seats[seat];
  place(s, bank);
  await positions.save([member]);
  assert.equal(positions.restore(member),false, 'the active seat is not a pending return');
  const file = join(dir,'rejoin-positions.json');
  assert.equal((await stat(file)).mode & 0o777,0o600);
  assert.doesNotMatch(await readFile(file,'utf8'),/private-account|mock|score|health/);
  const reloaded = new RejoinPositions(dir, now);
  assert.equal(reloaded.restore({...member,accountId:'a-different-account'}),false);
  assert.equal(reloaded.restore({...member,accountId:null}),false);
  assert.equal(reloaded.restore(member),true);
  assert.equal(reloaded.restore(member),false);
  reloaded.remember(member);
  assert.equal(reloaded.restore({...member, room:{key:'other',match}}),false);
  reloaded.remember(member);
  at += 600000;
  assert.equal(reloaded.restore(member),false);
  assert.equal(new RejoinPositions(dir, now).restore(member),false);
  await writeFile(file,'{');
  assert.equal(new RejoinPositions(dir, now).restore(member),false);
});

async function until(probe) {
  for (let i = 0; i < 400; i++) {
    const result = probe();
    if (result) return result;
    await delay(10);
  }
  assert.fail('Timed out waiting for ' + probe);
}
async function stage(t, guests = false, subject = handle => 'account/'+handle) {
  const stateDir = await mkdtemp(join(tmpdir(),'rax-restart-'));
  let app;
  t.after(async () => {
    if (app) await app.close();
    await rm(stateDir,{recursive:true,force:true});
  });
  async function restart() {
    if (app) {
      await app.announceShutdown(5);
      await app.close();
    }
    app = createRaxServer({guests,oneRoom:true,stateDir,listHandles:async()=>[],
      resolveHandleColors:async()=>null,verifyIdentity:async token=>({sub:subject(token),handle:token})});
    await app.ready;
    app.clock.stepping(true);
    app.server.listen(0,'127.0.0.1');
    await once(app.server,'listening');
  }
  await restart();
  const room = () => app.rooms.get(STAGE);
  async function enter(handle, extra = '', token) {
    const socket = new WebSocket('ws://127.0.0.1:' + app.server.address().port +
      '/play?room=' + STAGE + '&protocol=' + PROTOCOL + '&entry=sky' + (handle ? '&account=1' : '') + extra);
    const messages = [];
    socket.on('message', raw=>messages.push(JSON.parse(raw)));
    await once(socket,'open');
    socket.send(JSON.stringify(handle ? {type:'account',accessToken:handle,x:19,y:25,z:20} :
      {type:'identity',token,owner:'invented',x:19,y:25,z:20}));
    const reply = await until(()=>messages.find(m=>handle ? m.type==='presence' && m.self?.handle === handle : m.type==='identity'));
    const member = [...room().sessions.values()].find(m=>handle ? m.handle===handle && m.drone === extra.includes('drone=1') : m.owner===reply.owner);
    return {socket,member,messages,token:reply.token,get body(){return room().match.seats[member.seat];}};
  }
  async function leave(client, deliberate = false) {
    if (deliberate) client.socket.close(1000,'left');
    else client.socket.terminate();
    await until(()=> !room()?.sessions.has(client.member.ws));
  }
  return {enter,leave,room,restart};
}

async function buyPop({socket,body,messages}, bops=20) {
  body.bops=bops;
  body.player.midlife={phase:'hall'};
  const buy=JSON.stringify({type:'buy-pop',life:body.player.life});
  socket.send(buy);
  socket.send(buy);
  socket.send(JSON.stringify({type:'ping',at:123}));
  await until(()=>messages.find(m=>m.type==='pong' && m.at===123));
  delete body.player.midlife;
}

test('Pop follows the buyer across a deliberate exit, renamed handle, new seat and restart',async t=>{
  let original='alfa';
  const {enter,leave,room,restart}=await stage(t,false,h=>h===original?'first-buyer':'other/'+h);
  const a=await enter('alfa'), seat=a.member.seat;
  await buyPop(a);
  assert.equal(a.body.bops,12,'duplicate confirmation only spends once');
  assert.equal(room().match.snapshot().players[seat].pop,true);
  await leave(a,true);
  const next=await enter('bravo');
  assert.equal(next.member.seat,seat);
  assert.ok(!next.body.pop);
  await buyPop(next,7);
  assert.ok(!next.body.pop);
  assert.equal(next.body.bops,7);
  const again=await enter('alfa');
  assert.ok(again.body.pop);
  await buyPop(again);
  assert.equal(again.body.bops,20,'an owner cannot spend twice');
  await restart();
  original='renamed';
  assert.ok(!(await enter('alfa')).body.pop,'reusing the old handle grants nothing');
  assert.ok(!(await enter('bravo')).body.pop,'a failed purchase was never saved');
  const renamed=await enter('renamed');
  assert.ok(renamed.body.pop);
  await leave(renamed,true);
  await enter('renamed','&drone=1');
  assert.ok(room().match.seats[room().parked.get('renamed').seat].pop);
});

test('sunglasses stay with their buyer across seat reuse, a rename and a restart, even when off',async t=>{
  let original='alfa', at=0;
  const {enter,leave,room,restart}=await stage(t,false,h=>h===original?'owner':'other/'+h);
  const send=async (client,...commands)=>{
    for (const command of commands)
      client.socket.send(JSON.stringify({in:STAGE,life:client.body.player.life,...command}));
    client.socket.send(JSON.stringify({type:'ping',at:++at}));
    await until(()=>client.messages.some(m=>m.type==='pong' && m.at===at));
  };
  const buy={type:'buy-sunglasses',lens:'rose'}, wear={type:'wear-sunglasses',lens:'blue'};
  const a=await enter('alfa'), seat=a.member.seat;
  a.body.bops=40;
  await send(a,wear,buy);
  assert.equal(a.body.sunglasses,undefined,'no free lens or purchase in the bowl');
  a.body.player.midlife={phase:'hall'};
  await send(a,{...buy,in:'wrong'},{...buy,life:-1},{...buy,lens:'off'},{...buy,lens:'invalid'});
  assert.equal(a.body.bops,40);
  await send(a,buy,buy);
  delete a.body.player.midlife;
  assert.equal(a.body.bops,24);
  assert.equal(room().match.snapshot().players[seat].sunglasses,'rose');
  await send(a,wear,{...wear,lens:'orange',life:-1},{...wear,lens:'invalid'});
  assert.equal(a.body.sunglasses,'blue');
  assert.equal(a.body.bops,24);
  await leave(a,true);
  const next=await enter('bravo');
  assert.equal(next.member.seat,seat);
  await send(next,wear);
  assert.equal(next.body.sunglasses,undefined);
  const back=await enter('alfa');
  assert.equal(back.body.sunglasses,'blue');
  await send(back,{...wear,lens:'off'});
  assert.equal(back.body.sunglasses,'off');
  await restart();
  original='renamed';
  assert.equal((await enter('alfa')).body.sunglasses,undefined);
  const owner=await enter('renamed');
  assert.equal(owner.body.sunglasses,'off');
  owner.body.bops=16;
  owner.body.player.midlife={phase:'hall'};
  await send(owner,buy,wear);
  assert.equal(owner.body.sunglasses,'blue');
  assert.equal(owner.body.bops,16);
});

test('an @handle tee follows its buyer, changes only in the shop, and stays off when taken off',async t=>{
  const {enter,leave,room,restart}=await stage(t,false,h=>h==='alfa'?'owner':'other/'+h);
  let at=0;
  const send=async (client,...commands)=>{
    for (const command of commands)
      client.socket.send(JSON.stringify({in:STAGE,life:client.body.player.life,...command}));
    client.socket.send(JSON.stringify({type:'ping',at:++at}));
    await until(()=>client.messages.some(m=>m.type==='pong' && m.at===at));
  };
  const buy={type:'buy-tee',tee:'cheese'}, wear={type:'wear-tee',tee:'cheese'}, off={type:'wear-tee',tee:'off'};
  const a=await enter('alfa');
  a.body.bops=40;
  await send(a,buy,wear);
  assert.equal(a.body.tee,undefined);
  a.body.player.midlife={phase:'hall'};
  await send(a,wear,{...buy,in:'wrong'},{...buy,life:-1},{...buy,tee:'royal'},buy,buy);
  assert.deepEqual([a.body.bops,a.body.tee,a.body.tees],[24,'cheese',['cheese']]);
  await send(a,{...wear,tee:'lenko'});
  assert.equal(a.body.tee,'cheese','cannot wear what is not owned');
  delete a.body.player.midlife;
  await send(a,off);
  assert.equal(a.body.tee,'cheese');
  await leave(a,true);
  const next=await enter('bravo');
  assert.equal(next.body.tee,undefined);
  assert.equal(room().match.snapshot().players[next.member.seat].tee,undefined);
  await restart();
  const back=await enter('alfa');
  assert.equal(back.body.tee,'cheese');
  back.body.player.midlife={phase:'hall'};
  await send(back,off);
  assert.deepEqual([back.body.tee,back.body.tees],[undefined,['cheese']]);
});

test('an unrestricted guest keeps Pop with the issued guest identity alone',async t=>{
  const {enter,restart}=await stage(t,true);
  const guest=await enter(null);
  await buyPop(guest,8);
  assert.ok(guest.body.pop);
  assert.equal(guest.body.bops,0);
  await restart();
  assert.ok(!(await enter(null)).body.pop);
  const back=await enter(null,'',guest.token), body=back.body;
  assert.ok(body.pop);
  back.socket.send(JSON.stringify({type:'account',accessToken:'another'}));
  await until(()=>back.member.handle==='another');
  assert.equal(back.body,body);
  assert.ok(!back.body.pop,'signing in on a shared screen does not inherit a guest purchase');
});

test('two players survive a real server restart in reverse seat order, then a second restart', async t => {
  const {enter,restart} = await stage(t);
  const a = await enter('alfa'), b = await enter('bravo');
  assert.ok(a.body.player.skyEntry && b.body.player.skyEntry);
  place(a.body,bank);
  place(b.body,walk);
  const firstSeat = a.member.seat;
  await restart();
  const second = await enter('bravo'), first = await enter('alfa');
  assert.equal(second.member.seat, firstSeat);
  assert.deepEqual(eye(first.body.player),bank);
  assert.deepEqual(eye(second.body.player),walk);
  for (const {body} of [first,second]) {
    assert.ok(!body.player.skyEntry && !body.entryUntil);
    assert.deepEqual([body.player.score,body.player.health,body.player.vx,body.ack],[0,100,0,0]);
  }
  await restart();
  assert.deepEqual(eye((await enter('alfa')).body.player),bank);
  assert.deepEqual(eye((await enter('bravo')).body.player),walk);
});

test('lost connections resume, while a deliberate exit or a death starts fresh', async t => {
  const {enter,leave} = await stage(t);
  const a = await enter('alfa');
  place(a.body,bank);
  await leave(a);
  const other = await enter('bravo');
  assert.equal(other.body.player.skyEntry,true);
  const b = await enter('alfa');
  assert.deepEqual(eye(b.body.player),bank);
  await leave(b,true);
  const again = await enter('alfa');
  assert.equal(again.body.player.skyEntry,true);
  place(again.body,walk);
  again.body.player.alive = false;
  await leave(again);
  assert.equal((await enter('alfa')).body.player.skyEntry,true);
});

test('a parked body resumes at the saved position when its drone returns', async t => {
  const {room,enter,restart} = await stage(t);
  await enter('alfa','&drone=1');
  const parked = () => room().match.seats[room().parked.get('alfa').seat];
  place(parked(),walk);
  await restart();
  await enter('alfa','&drone=1');
  assert.deepEqual(eye(parked().player),walk);
});

test('only the issued guest token recovers a guest spot in a room allowing guests', async t => {
  const {enter,restart} = await stage(t,true);
  const a = await enter(null);
  place(a.body,walk);
  await restart();
  const stranger = await enter(null,'','a'.repeat(64));
  assert.ok(stranger.body.player.skyEntry);
  const returned = await enter(null,'',a.token);
  assert.deepEqual(eye(returned.body.player),walk);
});


test('a returning player in a full room restores only when a new seat opens', async t => {
  const {enter,leave} = await stage(t);
  const first = await enter('alfa');
  place(first.body,walk);
  await leave(first);
  const occupants = [];
  for (let i=0; i<MAX_PLAYERS; i++) occupants.push(await enter('pilot'+i));
  const queued = await enter('alfa');
  assert.equal(queued.member.seat,-1);
  await leave(occupants[3],true);
  await until(()=>queued.member.seat>=0);
  assert.deepEqual(eye(queued.body.player),walk);
  assert.equal(queued.member.onSpawn,undefined);
});
