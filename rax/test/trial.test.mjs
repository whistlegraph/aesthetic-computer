import assert from 'node:assert/strict';
import test from 'node:test';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';

// Exercise the current bowl and its stones, just as obby.test.mjs does.
const context=process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { CFG,EVENT_TICKS,HZ,MAX_PLAYERS,PROTOCOL,STAGE,STAGE_HALF,roofBoxes }=await import('../world.mjs');
const { Match }=await import('../match.mjs');
const { Room }=await import('../room.mjs');
const { OBBY_BUTTON }=await import('../obby.mjs');
const { GIB_ROOM }=await import('../partitions.mjs');
const { createRaxServer }=await import('../server.mjs');
if (context!==undefined) process.env.NODE_TEST_CONTEXT=context;

function pair(first,second) {
  const m=new Match();
  for (const trial of [first,second]) {
    const i=m.join();
    m.seats[i].trial=trial;
  }
  for(let i=0;i<HZ*3;i++) m.step();
  return m;
}
function advance(m) {
  for(const s of m.seats.filter(Boolean)) {
    const p=s.player;
    m.input(p.seat,[{seq:s.ack+1,fwd:0,right:0,yaw:p.yaw,pitch:p.pitch,buttons:0}]);
  }
  m.step();
}
function land(m) {
  const [a,b]=m.seats;
  const p=b.player;
  Object.assign(a.player,{x:p.x,z:p.z,y:p.y+1.9,vy:-3,onGround:false});
  advance(m);
  const bounce=m.events.find(e=>e.type==='bop');
  assert.ok(bounce && a.player.vy>0);
  for(let i=0;i<240&&!a.player.onGround;i++) advance(m);
  advance(m);
  assert.ok(a.player.onGround);
  return bounce;
}

test('both players feel every bop, only two handles bank points',()=>{
  for(const a of [false,true]) for(const b of [false,true]) {
    const m=pair(a,b), expected=a||b?0:1;
    if (!expected) m.onPlayerBop=()=>assert.fail('trial affected a soccer rally');
    const event=land(m);
    assert.equal(event.points,expected);
    assert.equal(event.combo,expected);
    assert.equal(m.seats[0].best||0,expected);
    assert.deepEqual(m.snapshot().bops.slice(0,2),[expected,0]);
  }
  const m=pair(false,true);
  Object.assign(m.seats[0],{pending:1,combo:1});
  assert.equal(land(m).points,0);
  assert.equal(m.seats[0].bops,1,'bank only the earlier counted contact');
});

test('a nearby trial cannot take an item, even by walking over it',()=>{
  for(const guest of [true,false]) {
    const m=pair(guest,false);
    Object.assign(m.seats[0].player,{x:0,z:-3,yaw:0,pitch:0});
    Object.assign(m.seats[1].player,{x:0,z:3,yaw:0,pitch:0});
    m.setObjects([{id:'ball',x:0,z:-3,item:'throw',geometry:{name:'Ball',
      boxes:[{x:0,y:.2,z:0,w:.4,h:.4,d:.4}]}}]);
    advance(m);
    assert.equal(m.items.get('ball').holder,guest?-1:0);
    assert.equal(m.ballBodies().length,guest?1:2);
  }
});
test('starting Flower beside a guest never puts a loaned gun in their hand',()=>{
  const m=new Match();
  m.half=STAGE_HALF;
  m.setWalls(roofBoxes(STAGE_HALF,STAGE));
  m.setStageScheme('practice');
  for (const trial of [true,false]) {
    const s=m.seats[m.join()];
    s.trial=trial;
    Object.assign(s.player,{x:0,y:CFG.eyeHeight,z:-10.05,onGround:true});
  }
  assert.equal(m.pressFlower(0),false);
  assert.ok(m.pressFlower(1));
  assert.ok(m.held(1));
  assert.ok(!m.held(0));
  assert.ok(!m.flowerWaiting.has(m.seats[0]));
});

test('a full room gives a handle priority, then seats a waiting trial again',()=>{
  const r=new Room(()=>{},{guests:false});
  const guests=Array.from({length:MAX_PLAYERS},()=>r.add({},false,false,true));
  assert.ok(guests.every(g=>g.seat>=0));
  const player=r.add({},true);
  player.handle='walker';
  player.ready=true;
  r.assign(player.handle);
  assert.ok(player.seat>=0 && !r.match.trialGuest(player.seat));
  assert.equal(guests.filter(g=>g.seat<0).length,1);
  r.remove(player.ws);
  assert.ok(guests.every(g=>g.seat>=0 && r.match.trialGuest(g.seat)));
});

async function fixture(t,guestPlay=true,transport={}) {
  const stateDir=await mkdtemp(join(tmpdir(),'rax-trial-'));
  const app=createRaxServer({stateDir,oneRoom:true,guests:false,guestPlay,
    listHandles:async()=>[],verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const clients=[];
  t.after(async()=>{
    for (const ws of clients) ws.terminate();
    await app.close();
    await rm(stateDir,{recursive:true,force:true});
  });
  async function connect(options={}) {
    const params=new URLSearchParams({room:STAGE,protocol:PROTOCOL,stay:'1',trial:'1',...options});
    const ws=new WebSocket('ws://127.0.0.1:'+app.server.address().port+'/play?'+params,transport);
    clients.push(ws);
    const seen=[];
    ws.on('message',body=>seen.push(JSON.parse(body)));
    const until=async test=>{
      for (let i=0;i<150&&!seen.some(test);i++) await delay(15);
      const m=seen.find(test);
      assert.ok(m,'missing '+test);
      return m;
    };
    const welcome=await until(m=>m.type==='welcome');
    const send=data=>ws.send(JSON.stringify(data));
    return {seen,welcome,until,send};
  }
  return {app,connect};
}
test('the first deliberate screen choice explains the handle requirement, passive focus stays quiet',async t=>{
  const {connect}=await fixture(t);
  for (const [type,reason] of [['tower-station','radio'],['no-paint-press','paint'],['piano-voice','piano']]) {
    const {send,until}=await connect();
    send({type:'screen-focus',in:STAGE,id:'panel:pool-panel'});
    send({type,in:STAGE});
    const first=await until(p=>p.type==='handle-needed');
    assert.equal(first.reason,reason);
  }
});
test('a trial needs a handle to buy or wear sunglasses even with a full shop bank',async t=>{
  const {app,connect}=await fixture(t);
  const {welcome,send,until}=await connect({room:GIB_ROOM});
  const s=app.rooms.get(GIB_ROOM).match.seats[welcome.seat];
  s.bops=16;
  for(const type of ['wear-sunglasses','buy-tee','wear-tee','buy-sunglasses'])
    send({type,in:GIB_ROOM,life:s.player.life,lens:'rose',tee:'cheese'});
  assert.equal((await until(p=>p.type==='handle-needed')).reason,'bops');
  assert.equal(s.sunglasses,undefined);
  assert.equal(s.tee,undefined);
  assert.equal(s.bops,16);
});

test('a trial takes ordinary movement and the obby only, then promotes on verified login',async t=>{
  const {app,connect}=await fixture(t);
  const {welcome,seen,send,until}=await connect();
  assert.equal(welcome.guests,false);
  assert.equal(welcome.seat,0);
  assert.ok((await until(m=>m.type==='presence' && m.self)).self.trial);
  const room=app.rooms.get(STAGE),m=room.match,s=m.seats[0];
  assert.ok(m.trialGuest(0));
  m.now=()=>Date.UTC(2026,11,13);
  send({type:'input',in:STAGE,commands:[{seq:1,fwd:1,right:0,yaw:0,pitch:0,buttons:1,jumpPressed:true,
    bike:true,fire:true,punch:1,drop:true,use:true,kick:true,stageScheme:'flying-heads',chalk:{x:0,y:0,z:0}}]});
  await until(p=>p.type==='handle-needed');
  await until(p=>p.players && s.ack===1);
  assert.ok(s.last.fwd && s.last.buttons===1 && s.last.jumpPressed);
  for(const key of ['use','bike','fire','kick','drop','punch','chalk','stageScheme']) assert.ok(!s.last[key],key);
  assert.equal(m.stageScheme,'practice');
  for(const type of ['soccer-open','saber-open','flower-open','wings-take','take-drone','no-paint-press'])
    send({type,in:STAGE});
  Object.assign(s.player,{x:10*Math.sin(OBBY_BUTTON.bearing),z:10*Math.cos(OBBY_BUTTON.bearing),
    y:CFG.eyeHeight,onGround:true,vx:0,vy:0,vz:0});
  send({type:'obby-open',in:STAGE});
  await until(p=>p.obby);
  assert.ok(m.obby);
  assert.ok(!m.flower);
  assert.ok(!seen.some(p=>p.type==='gate'));
  send({type:'account',accessToken:'walker'});
  const signed=await until(p=>p.self?.handle==='walker');
  assert.equal(signed.self.seat,0);
  assert.equal(m.trialGuest(0),false);
  assert.equal(m.seats[0],s);
  send({type:'input',in:STAGE,commands:[{seq:2,fwd:0,right:0,yaw:0,pitch:0,use:true}]});
  await until(p=>p.players && s.ack===2);
  assert.equal(s.last.use,true);
});

test('AC screen labels follow the sender through guest play, sign-in and return', async t => {
  const {app,connect}=await fixture(t);
  const visitor=await connect(), peer=await connect();
  const room=app.rooms.get(STAGE);
  const seat=visitor.welcome.seat;
  const person=p=>p.members?.find(m=>m.seat===seat);
  const tell=view=>visitor.send({type:'ac-view', in:STAGE, seat:peer.welcome.seat, view});
  await peer.until(p=>p.self && person(p));
  const player=room.match.seats[seat];
  const session=[...room.sessions.values()].find(m=>m.seat===seat);
  const activity=session.lastSeatInputAt;
  peer.seen.length=0;
  visitor.send({type:'ac-view', in:'elsewhere', view:'piece'});
  tell('prompt with private words');
  tell({piece:'private'});
  tell(undefined);
  visitor.send({type:'ping',at:32});
  await visitor.until(p=>p.type==='pong' && p.at===32);
  assert.equal(session.acView,undefined);
  tell('prompt');
  const prompt=await peer.until(p=>person(p)?.acView==='prompt');
  assert.equal(prompt.self.acView,undefined);
  assert.equal(room.members[seat].acView,undefined,'screen state stays out of recorded seats');
  assert.equal(room.public(session).acView,undefined,'a parked body cannot inherit a screen');
  peer.seen.length=0;
  tell('prompt');
  await delay(160);
  assert.ok(!peer.seen.some(p=>p.type==='presence'),'identical reports stay quiet');
  visitor.send({type:'account',accessToken:'walker'});
  await peer.until(p=>person(p)?.handle==='walker' && person(p).acView==='prompt');
  tell('piece');
  await peer.until(p=>person(p)?.acView==='piece');
  visitor.seen.length=peer.seen.length=0;
  const first=await visitor.until(p=>p.type==='snapshot');
  const second=await visitor.until(p=>p.type==='snapshot' && p.tick>first.tick);
  assert.equal(first.tick % EVENT_TICKS,0);
  assert.equal(second.tick-first.tick,EVENT_TICKS);
  await peer.until(p=>p.type==='snapshot' && p.tick>first.tick && p.tick<second.tick);
  peer.seen.length=0;
  tell('prompt');
  tell(null);
  const playing=await peer.until(p=>person(p)?.handle==='walker' && !person(p).acView);
  await visitor.until(p=>p.type==='snapshot' && p.tick>second.tick && p.tick % EVENT_TICKS);
  assert.ok(!('acView' in person(playing)));
  assert.equal(room.match.seats[seat],player);
  assert.equal(session.lastSeatInputAt,activity,'a screen change is not player input');
});

test('only game pages in the bowl or shop can take a trial seat',async t=>{
  const {connect}=await fixture(t);
  for(const flags of [{watch:1},{wait:1},{room:'studio'},{trial:0},{stay:0}])
    assert.equal((await connect(flags)).welcome.seat,-1);
  assert.equal((await connect({room:GIB_ROOM})).welcome.seat,0);
  const off=await fixture(t,false);
  assert.equal((await off.connect()).welcome.seat,-1);
});

test('a signed-out TV can trade its gold eye for a trial and back on the same socket',async t=>{
  const {app,connect}=await fixture(t);
  const {welcome,seen,send,until}=await connect({trial:0});
  assert.ok(welcome.guestPlay);
  assert.equal(welcome.seat,-1);
  send({type:'identity',surface:'ff1'});
  await until(m=>m.type==='identity');
  const room=app.rooms.get(STAGE), [screen]=room.sessions.values();
  assert.ok(screen.ff1 && !screen.trial && screen.seat<0);
  const owner=screen.owner;
  for (let i=0;i<2;i++) {
    seen.length=0;
    send({type:'pair'});
    const pair=await until(m=>m.type==='pair' && m.code);
    send({type:'guest-play'});
    const seated=await until(m=>m.self?.trial && m.self.seat>=0);
    assert.ok(room.match.trialGuest(seated.self.seat));
    assert.equal((await app.pairing.approve(pair.code,'old-scan','phone')).status,410);
    seen.length=0;
    send({type:'guest-watch'});
    await until(m=>m.type==='role' && m.seat===-1);
    await until(m=>m.type==='gate' && m.needs==='account');
    const eye=await until(m=>m.self?.seat===-1 && !m.self.trial);
    assert.equal(eye.self.owner,owner);
    assert.ok(!eye.self.drone && !eye.self.canTakeBody);
    assert.equal(room.match.count,0);
    assert.equal(room.parked.size,0);
  }
  // A late release must never sign out a player who has since paired.
  send({type:'pair'});
  const fresh=await until(m=>m.type==='pair' && m.code);
  assert.equal((await app.pairing.approve(fresh.code,'walker','phone')).status,200);
  await until(m=>m.self?.handle==='walker' && m.self.seat>=0);
  send({type:'guest-watch'});
  send({type:'guest-play'});
  send({type:'ping',at:731});
  await until(m=>m.type==='pong' && m.at===731);
  assert.ok(screen.seat>=0 && !screen.trial && screen.handle==='walker');
});

test('a TV play request respects spectator-only connections and disabled guest play',async t=>{
  for (const guestPlay of [true,false]) {
    const {app,connect}=await fixture(t,guestPlay);
    for (const options of guestPlay ? [{watch:1},{wait:1},{stay:0}] : [{}]) {
      const {send,until}=await connect({trial:0,...options});
      send({type:'identity',surface:'ff1'});
      send({type:'guest-play'});
      await until(m=>m.type==='identity');
      assert.equal(app.rooms.get(STAGE).match.count,0);
    }
  }
});

test('a full shop returns the visitor to their game, a full exit waits for a place',async t=>{
  // Keep all 32 local clients reading while the runner is under load.
  // Compression and its worker queue are not part of seat assignment.
  const {app,connect}=await fixture(t,true,{perMessageDeflate:false});
  const {shopCentre}=await import('../gib-place.mjs');
  const {gate,showroom}=await import('../midlife.mjs');
  const all=Array.from({length:MAX_PLAYERS});
  const shoppers=await Promise.all(all.map(()=>connect({room:GIB_ROOM})));
  const shop=app.rooms.get(GIB_ROOM);
  assert.equal(shop.match.count,MAX_PLAYERS);
  const group=shop.match.seats.map(s=>s.player);
  for(const [i,p] of group.entries())
    assert.ok(group.slice(0,i).every(q=>Math.hypot(p.x-q.x,p.z-q.z)>.85),'arrivals are spaced apart');
  const [first]=await Promise.all(all.map(()=>connect()));
  const bowl=app.rooms.get(STAGE),p=bowl.match.seats[first.welcome.seat].player;
  Object.assign(p,{alive:false,drowned:true,health:0,respawnAt:bowl.match.tick+10,
    midlife:{x:0,y:0,z:gate.z+.2,phase:'hall',kind:'water',tick:bowl.match.tick}});
  await first.until(m=>m.type==='gib-full' && m.entering);
  await first.until(m=>m.players?.[first.welcome.seat]?.life===p.life+1);
  assert.ok(!first.seen.some(m=>m.type==='travel'));
  const {x,z}=showroom.exit;
  Object.assign(shop.match.seats[shoppers[0].welcome.seat].player,
    {x:-x,z:z-shopCentre,y:CFG.eyeHeight,onGround:true});
  await shoppers[0].until(m=>m.type==='gib-full' && !m.entering);
  assert.equal(shop.match.count,MAX_PLAYERS);
  const ws=[...bowl.sessions.values()].find(m=>m.seat===first.welcome.seat).ws;
  ws.close();
  await shoppers[0].until(m=>m.type==='travel' && m.room===STAGE);
  assert.equal(shop.match.count,MAX_PLAYERS-1);
  assert.equal(bowl.match.count,MAX_PLAYERS);
});
