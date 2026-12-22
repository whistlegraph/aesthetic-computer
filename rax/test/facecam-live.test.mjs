import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { livePuppets, packPose, validPose } from '../facecam-live.mjs';
import { previewPose, rest } from '../facecam-pose.mjs';
import { originQuery } from '../spectator-state.mjs';

test('only the bounded animation controls reach the wire', () => {
  const source = {...rest, gazeX:-.412, smile:.717, yaw:5, shrug:-1, landmarks:[[5,6]], image:'pixels'};
  const pose = packPose(source);
  assert.deepEqual(pose,[73,0,0,0,0,-41,0,0,0,72,0,0,0,0,-25]);
  assert.ok(validPose(pose));
  for (const bad of [null,source,[...pose,0],pose.slice(1),new Array(15),
    ...[-74,'1',.5,NaN,null,{},Infinity].map(v => [v,...pose.slice(1)])]) assert.equal(validPose(bad),false);
});

test('follow the subject, discard old poses on stop, timeout, seat or room change', () => {
  const live = livePuppets();
  const a = {handle:'a',seat:1}, b = {handle:'b',seat:2}, members = [a,b];
  const pose = packPose(previewPose(600));
  live.receive({...a,pose},members,30);
  live.receive({...b,pose},members,60);
  assert.equal(live.frame(members,100,2).look,b);
  assert.equal(live.frame(members,100,-1).look,a);
  live.receive({...b,pose:null},members,110);
  assert.equal(live.frame(members,120,2).look,a);
  assert.equal(live.frame(members,631,1),null);
  live.receive({...a,pose},members,650);
  assert.equal(live.frame([{...a,idle:true}],660,1),null);
  live.receive({...a,pose},members,680);
  assert.equal(live.frame([{...b,seat:1}],690,1),null);
  live.receive({...a,pose},members,710);
  live.clear();
  assert.equal(live.frame(members,730,1),null);
});

test('only a verified controller can send motion to subscribed spectators in the room',async t => {
  const app = createRaxServer({guests:true,oneRoom:true,listHandles:async()=>[],
    verifyIdentity:async handle => ({handle,sub:'test:'+handle}), resolveHandleColors:async()=>null});
  const sockets = [];
  t.after(async () => {
    for (const ws of sockets) ws.terminate();
    await app.close();
  });
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  async function connect(query) {
    const ws = new WebSocket('ws://127.0.0.1:'+app.server.address().port+'/play?'+query);
    sockets.push(ws);
    const peer = {poses:[], send: m => ws.send(JSON.stringify(m))};
    ws.on('message',raw => {
      const data = JSON.parse(raw);
      if (data.type === 'facecam-pose') peer.poses.push(data);
      else if (data.type === 'presence') peer.self = data.self;
      else if (data.type === 'welcome') peer.room = data.room;
    });
    await once(ws,'open');
    return peer;
  }
  async function until(ready) {
    for (let i=0; i<300 && !ready(); i++) await delay(10);
    assert.ok(ready());
  }
  const play = originQuery.replace('watch=1','puppets=1');
  const [actor,guest,watcher,film] = await Promise.all([
    connect(play+'&account=1'),connect(play),connect(originQuery+'&puppets=1'),connect(originQuery),
  ]);
  actor.send({type:'account',accessToken:'player'});
  await until(() => actor.self?.seat>=0 && guest.self?.seat>=0 && actor.room);
  const pose = packPose(previewPose(800));
  const packet = {type:'facecam-pose',in:actor.room,pose,handle:'fake',seat:42,landmarks:[12],image:'never'};
  guest.send(packet);
  watcher.send(packet);
  actor.send({...packet,in:'elsewhere'});
  actor.send({...packet,pose:[...pose,5]});
  actor.send({...packet,pose:pose.map(()=>1000)});
  await delay(120);
  assert.deepEqual(watcher.poses,[]);
  actor.send(packet);
  actor.send(packet);
  actor.send({...packet,pose:null});
  actor.send({...packet,pose:null});
  await until(()=>watcher.poses.at(-1)?.pose===null);
  assert.deepEqual(watcher.poses,[pose,null].map(pose=>({type:'facecam-pose',seat:actor.self.seat,handle:'player',pose})));
  for (const peer of [guest,actor,film]) assert.deepEqual(peer.poses,[]);
});
