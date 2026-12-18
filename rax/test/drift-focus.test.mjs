import {test} from 'node:test';
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {setTimeout as delay} from 'node:timers/promises';
import WebSocket from 'ws';
// The default test world has the older tower where production has the bowl.
const context=process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const {BARE_STAGE,STAGE,PROTOCOL}=await import('../world.mjs');
const {createRaxServer}=await import('../server.mjs');
const {driftCabinets}=await import('../rail-bank.mjs');
if(context!==undefined)process.env.NODE_TEST_CONTEXT=context;

test('Origin checks the driver, glass, focus, life and socket for every cart input',{skip:!BARE_STAGE},async t=>{
  const handles=['trucker','ferry'];
  const app=createRaxServer({
    guests:false,listHandles:async()=>handles,resolveHandleColors:async()=>null,
    verifyIdentity:async token=>handles.includes(token) && {handle:token,sub:'test:'+token},
  });
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const peers=[];
  t.after(async()=>{for(const {ws} of peers)ws.terminate();await app.close();});
  async function wait(condition) {
    const end=performance.now()+5000;
    while(!condition() && performance.now()<end)await delay(12);
    assert.ok(condition(),String(condition));
  }
  async function join(token) {
    const url='ws://127.0.0.1:'+app.server.address().port+'/play?room='+STAGE+
      '&protocol='+PROTOCOL+(token?'':'&watch=1');
    const ws=new WebSocket(url,token?{headers:{authorization:'Bearer '+token}}:{});
    const p={
      ws,states:[],
      send:msg=>ws.send(JSON.stringify({in:STAGE,...msg})),
      focus:side=>p.send({type:'screen-focus',id:side===null?null:'panel:'+driftCabinets[side].face.id,
        zoom:1,peekX:0,peekY:0}),
      drive:(side,extra={})=>p.send({type:'drift-drive',side,turn:0,buttons:1,...extra}),
    };
    peers.push(p);
    ws.on('message',text=>{
      const msg=JSON.parse(text);
      if(msg.type==='presence')p.roster=msg.members;
      if(msg.type==='drift-state')p.states.push(msg);
    });
    await once(ws,'open');
    await wait(()=>p.roster?.some(m=>m.handle===(token||handles[0]) && m.seat>=0));
    p.seat=token?p.roster.find(m=>m.handle===token).seat:-1;
    p.send({type:'drift-watch',on:true});
    await wait(()=>p.states.length);
    return p;
  }
  const a=await join(handles[0]), b=await join(handles[1]), viewer=await join();
  const state=()=>viewer.states.at(-1);
  const empty=()=>state().seats.every(s=>s===-1);
  assert.ok(empty());
  a.drive(0);
  viewer.focus(0); viewer.drive(0,{seat:a.seat});
  b.focus(1); b.drive(0); b.drive(1,{in:'lobby'});
  await delay(150);
  a.focus(0); a.drive(0,{turn:300}); a.drive(1);
  await delay(100);
  assert.ok(empty());
  a.drive(0,{s:1000,winner:0,seat:b.seat});
  await wait(()=>state().seats[0]===a.seat);
  assert.deepEqual(state().seats,[a.seat,-1]);
  assert.equal(state().race.cars[0].s,0);
  b.drive(1);
  await wait(()=>state().race.mode==='count');
  assert.deepEqual(state().seats,[a.seat,b.seat]);
  assert.ok(viewer.states.every(m=>!JSON.stringify(m).includes(handles[0])));
  a.focus(1);
  await wait(()=>state().seats[0]===-1);
  assert.equal(state().race.mode,'wait');
  a.drive(0);
  await delay(100);
  assert.deepEqual(state().seats,[-1,b.seat]);
  a.focus(0);a.drive(0);
  await wait(()=>state().race.mode==='count');
  app.rooms.get(STAGE).match.seats[b.seat].player.life++;
  await wait(()=>state().seats[1]===-1);
  assert.equal(state().race.ready,1);
  b.drive(1);
  await delay(90);
  assert.deepEqual(state().seats,[a.seat,-1]);
  await wait(empty);
  b.focus(1); b.drive(1);
  await wait(()=>state().seats[1]===b.seat);
  b.ws.terminate();
  await wait(empty);
  assert.equal(state().race.mode,'wait');
});
