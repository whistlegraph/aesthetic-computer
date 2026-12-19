import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { BARE_STAGE, PROTOCOL, STAGE } from '../world.mjs';
import { OSKIE_PANEL, POOL_PANEL } from '../bowl-walk.mjs';
import { paintScreen } from '../no-paint.mjs';
import { dockPose, peek } from '../dock.mjs';
import { guestLenses, guestShot } from '../flyover.mjs';
import { packPicture } from '../oskie-stream.mjs';
import { gardenPlayer } from './oskie-probe.mjs';

test('the physical gold eye tracks the subject’s stone and leaves overview alone',()=>{
  const player={x:1,y:2,z:3,alive:true};
  const watchers=['orbit','chase','overview'].map(mode=>({seat:-1,guestView:{subject:1,mode}}));
  const actor={seat:1};
  const lenses=()=>[...guestLenses([...watchers,actor],()=>player,2,16)];
  const normal=lenses();
  for (const [id,face] of [['panel:oskie-panel',OSKIE_PANEL],['panel:pool-panel',POOL_PANEL],['panel:no-paint',paintScreen]]) {
    actor.screenFocus={id,zoom:1,peekX:.2,peekY:-.4};
    const at=dockPose(face,{sx:1,sy:1});
    peek(at,face,at.back,.2,-.4);
    const [orbit,chase,overview]=lenses();
    for (const key of ['x','y','z','yaw','pitch']) {
      assert.equal(orbit[key],at[key]);
      assert.equal(chase[key],at[key]);
    }
    assert.deepEqual(overview,normal[2]);
  }
  actor.idle=true;
  assert.deepEqual(lenses(),normal);
  actor.idle=false;
  player.alive=false;
  assert.equal(lenses()[0].x,guestShot('orbit',null,2,16,1).x);
});

test('the No Paint guest eye faces the whole screen without following a player',()=>{
  const guest={seat:-1,guestView:{mode:'nopaint',subject:-1}};
  const [lens]=guestLenses([guest],()=>null,2,16);
  const at=dockPose(paintScreen,{sx:1,sy:1});
  for (const key of ['x','y','z','yaw','pitch']) assert.ok(Math.abs(lens[key]-at[key])<1e-6,key);
});

test('focus belongs to a seated player, is bounded and expires on silence and handover',async t=>{
  const app=createRaxServer(gardenPlayer);
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const sockets=[];
  t.after(async()=>{ for(const ws of sockets) ws.terminate(); await app.close(); });
  const wait=async check=>{
    const end=performance.now()+5000;
    while(!check() && performance.now()<end) await delay(15);
    assert.ok(check());
  };
  const join=async (body=false)=>{
    const ws=new WebSocket('ws://127.0.0.1:'+app.server.address().port+'/play?room='+STAGE+'&protocol='+PROTOCOL+
      (body?'':'&watch=1'),body?{headers:{authorization:'Bearer garden-test'}}:{});
    sockets.push(ws);
    const peer={send:msg=>ws.send(JSON.stringify(msg)),seen:[],video:[]};
    ws.on('message',text=>{
      const msg=JSON.parse(text);
      if (msg.type==='presence') peer.roster=msg.members;
      if (msg.type==='screen-focus') peer.seen.push(msg);
      if (msg.type==='oskie-frame' || msg.type==='oskie-end') peer.video.push(msg.type);
    });
    await once(ws,'open');
    await wait(()=>peer.roster?.some(m=>m.handle==='gardener' && m.seat>=0));
    return peer;
  };
  const owner=await join(true), viewer=await join();
  const actor=()=>viewer.roster.find(m=>m.handle==='gardener');
  const focus={type:'screen-focus',in:STAGE,id:BARE_STAGE?'panel:oskie-panel':'panel:tower-dial',zoom:1,peekX:0,peekY:0};
  viewer.send({...focus,seat:actor().seat});
  owner.send({...focus,in:'lobby'});
  owner.send({...focus,id:'panel:private-window'});
  owner.send({...focus,id:'screen:missing'});
  owner.send({...focus,zoom:'2'});
  await delay(200);
  assert.deepEqual(viewer.seen,[]);
  owner.send({...focus,zoom:99,peekY:-2,seat:44,x:100,name:'local'});

  await wait(()=>viewer.seen.length);
  const accepted={id:focus.id,zoom:5,peekX:0,peekY:-1};
  assert.deepEqual(viewer.seen.at(-1).list,[[actor().seat,accepted]]);
  const late=await join();
  assert.deepEqual(late.roster.find(m=>m.seat===actor().seat).screenFocus,accepted);
  await wait(()=>viewer.seen.at(-1)?.list.length===0);
  owner.send(focus);
  await wait(()=>viewer.seen.at(-1)?.list.length===1);
  const frame={type:'oskie-frame',in:STAGE,picture:packPicture(new Uint8ClampedArray(256*256*4))};
  if (BARE_STAGE) {
    owner.send(frame);
    await wait(()=>viewer.video.at(-1)==='oskie-frame');
  }
  const next=await join(true);
  await wait(()=>viewer.seen.at(-1)?.list.length===0);
  if (BARE_STAGE) {
    assert.equal(viewer.video.at(-1),'oskie-end');
    next.send(frame);
    await wait(()=>viewer.video.at(-1)==='oskie-frame');
  }
  owner.send(focus);
  await delay(150);
  assert.deepEqual(viewer.seen.at(-1).list,[]);
  const id=BARE_STAGE?'panel:pool-panel':'panel:tower-dial';
  next.send({...focus,id});
  await wait(()=>viewer.seen.at(-1)?.list[0]?.[1].id===id);
  if (BARE_STAGE) {
    await delay(80);
    next.send({...focus,id:'panel:no-paint'});
    await wait(()=>viewer.seen.at(-1)?.list[0]?.[1].id==='panel:no-paint');
  }
  next.send({type:'screen-focus',in:STAGE,id:null});
  await wait(()=>viewer.seen.at(-1)?.list.length===0);
});
