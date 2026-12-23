import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';

const context=process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { createRaxServer }=await import('../server.mjs');
const { STAGE,CFG,PROTOCOL }=await import('../world.mjs');
const { COURTS,LANDING,PLAYROOMS }=await import('../world-paths.mjs');
const { crossing,walks,walkFrom,walkArrival,walkAllowed,east }=await import('../world-walk.mjs');
const { rackApproach }=await import('../raxette.mjs');
const { command }=await import('../net.mjs');
if(context!==undefined) process.env.NODE_TEST_CONTEXT=context;

test('each doorway has two physical ends and a return that faces away from it',()=>{
  assert.equal(walks.length,13);
  for (const link of walks) for (const back of [false,true]) {
    const room=back?link.to:link.from, {centre:c,nx,nz,out}=walkFrom(room).find(g=>g.link===link);
    const p={x:c.x-.06*nx,z:c.z-.06*nz,y:c.y,alive:true,vx:5*nx,vz:5*nz,yaw:Math.atan2(nx,nz)*180/Math.PI};
    const stride={yaw:p.yaw,fwd:1,right:0};
    const gate=crossing(room,p,stride);
    assert.equal(gate?.out,out,link.id);
    assert.equal(crossing(room,p,{yaw:p.yaw}),null);
    assert.equal(crossing(room,p,{yaw:p.yaw,right:1}),null);
    assert.equal(crossing(room,{...p,x:p.x-nx*2,z:p.z-nz*2},stride),null);
    const at=walkArrival(gate,p);
    assert.equal(crossing(out,{...at,alive:true},{...stride,yaw:at.yaw}),null);
    assert.ok(Math.abs(Math.hypot(at.vx,at.vz)-5)<1e-5);
  }
  const p={x:east.site.x,y:1.8,z:0,vx:2,vz:11,alive:true};
  assert.equal(crossing(STAGE,p,{yaw:90,fwd:1}),null,'a passing board keeps its line');
  for(const gate of walkFrom(LANDING)){
    const room={match:{seats:[{trial:true}]}};
    assert.equal(walkAllowed(room,0,gate),gate.back || !gate.link.part &&
      [PLAYROOMS,...Object.values(COURTS)].includes(gate.out));
  }
});

const waitFor=async(test,why)=>{
  for(let i=0;i<220;i++) { if(test())return; await delay(10); }
  assert.fail(why);
};

async function park(t) {
  const app=createRaxServer({guests:true,defaultBowlMode:'open',listHandles:async()=>[]});
  const clients=[];
  t.after(async()=>{for (const ws of clients)ws.close();await app.close();});
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const join=async key=>{
    const n=app.rooms.get(key)?.match.count||0;
    const ws=new WebSocket('ws://127.0.0.1:'+app.server.address().port+'/play?room='+key+'&protocol='+PROTOCOL+'&stay=1');
    clients.push(ws);
    const moves=[];
    ws.on('message',s=>{
      const packet=JSON.parse(s);
      if(packet.type==='travel') moves.push(packet);
    });
    await waitFor(()=>app.rooms.get(key)?.match.count>n,'join '+key);
    return {ws,moves,member:[...app.rooms.get(key).sessions.values()].at(-1)};
  };
  return {app,join};
}

test('entering a court leaves Origin live, and drawing the second saber starts only that court',async t=>{
  const {app,join}=await park(t);
  await join(STAGE);
  const {member,moves}=await join(STAGE);
  const home=app.rooms.get(STAGE).match;
  const step=async(x,z,yaw,out)=>{
    const m=member.room.match,s=m.seats[member.seat];
    Object.assign(s.player,{x,z,y:CFG.eyeHeight,skyEntry:false,onGround:true,vx:0,vy:0,vz:0});
    m.input(member.seat,[command({seq:s.ack+1,yaw,pitch:0,fwd:1,right:0,buttons:0})]);
    await waitFor(()=>member.room.key===out && moves.at(-1)?.room===out,'cross to '+out);
    assert.ok(member.seat>=0 && moves.at(-1).here);
  };
  await step(east.site.x-.04,0,90,LANDING);
  await step(0,5.92,0,COURTS.saber);
  const court=member.room.match;
  assert.deepEqual(court.duel.holders,[null,null]);
  assert.equal(home.count,1);
  assert.equal(court.slab?.ship,true);
  await join(COURTS.saber);
  for (const [m,seat] of [[home,0],[court,0],[court,1]]) {
    Object.assign(m.seats[seat].player,{...rackApproach(seat),y:CFG.eyeHeight,onGround:true});
    assert.equal(m.pressStone('saber',seat),m===court);
  }
  assert.deepEqual(court.duel.holders,[0,1]);
  assert.ok(court.duel.startedAt!=null);
  assert.equal(home.bowlScheme,null);
  assert.deepEqual(moves.map(m=>m.window),['walk-east','walk-saber']);
});

test('only Playrooms lends a car, and Origin shares its second trampoline in open play',async t=>{
  const {app,join}=await park(t);
  for (const key of [STAGE,PLAYROOMS,COURTS.rocket]) {
    await join(key);
    const m=app.rooms.get(key).match;
    m.syncBowl();
    assert.equal(!!m.rc,key===PLAYROOMS,key);
    assert.equal(!!m.trampBowl,key===PLAYROOMS || key===STAGE,key);
  }
});
