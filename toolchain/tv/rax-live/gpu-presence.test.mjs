import assert from "node:assert/strict";
import test from "node:test";
import { EventEmitter } from "node:events";
import { PassThrough } from "node:stream";
import { setImmediate as settle } from "node:timers/promises";
import { remoteGpu } from "./gpu-presence.mjs";
import { presenceLease } from "./gpu-show.mjs";
import { WebSocketServer } from "ws";
import { once } from "node:events";
import { followStation, stationRoute } from "./follow.mjs";

test("the route probe validates a private challenge without signing in",async t=>{
  const server = new WebSocketServer({port:0,host:"127.0.0.1"});
  t.after(()=>server.close());
  await once(server,"listening");
  const url="ws://127.0.0.1:"+server.address().port;
  let messages=0;
  server.on("connection",(socket,request)=>{
    socket.on("message",()=>messages++);
    socket.send(JSON.stringify({type:"tv-challenge",nonce:request.url==="/tv"?"b".repeat(48):"invalid"}));
  });
  assert.deepEqual(await stationRoute(url+"/tv"),{ready:true});
  assert.deepEqual(await stationRoute(url+"/other"),{ready:false});
  assert.equal(messages,0);
});

test("the relay waits for a positive lease, cuts chat on loss, and fails closed",async()=>{
  let t=0;
  const input=new PassThrough(), control=presenceLease(input,()=>t);
  const waiting=control.start();
  input.write("playing\n");
  await waiting;
  assert.deepEqual(control.current(),{present:true,live:false,lost:false});
  input.write("live\n");
  assert.deepEqual(control.current(),{present:true,live:true,lost:false});
  t=4000;
  assert.deepEqual(control.current(),{present:false,live:false,lost:false});
  t=8000;
  assert.equal(control.current().lost,true);
  input.write("away\n");
  assert.deepEqual(control.current(),{present:false,live:false,lost:false});
  input.end();
  await settle();
  assert.equal(control.signal.aborted,true);
  for (const first of ["away","run arbitrary","playing extra",""]) {
    const stream=new PassThrough(), lease=presenceLease(stream);
    stream.end(first+"\n");
    await assert.rejects(lease.start(),/lease/);
    lease.close();
  }
});

function fake() {
  const source = Object.assign(new EventEmitter(),{
    stdin:new PassThrough(),stdout:new PassThrough(),kill() {this.killed=true;},
  });
  const relay = presenceLease(source.stdin);
  const state={orders:0,deleted:0,commands:[]};
  source.stdin.on("data",b=>state.commands.push(b.toString().trim()));
  const gpu = remoteGpu({session:()=>({
    async acquire({signal,stage,until}) {
      assert.ok(!signal.aborted && until>Date.now() && until<=Date.now()+7200000);
      state.orders++;
      stage("ordering");
      stage("booting");
      return source;
    },
    async release() {state.deleted++;relay.close();},
  })});
  return {source,state,gpu,relay};
}

test("the signed presence controller gates remote chat, reports quality, then releases on departure",async()=>{
  const {source,state,gpu,relay}=fake();
  let time=0,checks=0,visible=false;
  const station=followStation({publish:true,gpu,clock:()=>time,
    preflight:async()=>{},check:async()=>{checks++;return visible;},mark:async()=>{}});
  const sample=playing=>station.receive({type:"tv-presence",playing});
  for(time=0;time<=5000;time+=1000) sample(true);
  await settle();
  assert.equal(state.orders,1);
  assert.equal(checks,1);
  source.stdout.write("preparing\n");
  assert.equal(sample(true).phase,"preparing");
  source.stdout.write("camera\n");
  await settle();
  assert.equal(checks,2);
  assert.equal(sample(true).phase,"camera");
  await relay.start();
  assert.equal(relay.current().live,false);
  source.stdout.write("ready\n");
  assert.equal(sample(true).phase,"encoding");
  visible=true;
  source.stdout.write("live\n");
  sample(true);
  await settle();
  assert.equal(relay.current().live,true);
  source.stdout.write("Chat incoming\nCamera 30 fps audio ok\nChat incoming discard\nCamera 60 fps audio ok\n");
  const live=sample(true);
  assert.equal(live.phase,"live");
  assert.equal(live.chat,"incoming");
  assert.deepEqual(live.quality,{fps:30,audio:"ok"});
  assert.equal(sample(false).phase,"ending");
  assert.equal(relay.current().live,false);
  time+=15000;
  sample(false);
  await settle();
  assert.equal(source.killed,true);
  assert.equal(state.deleted,1);
  assert.deepEqual(new Set(state.commands),new Set(["playing","live","away"]));
  await station.close();
  assert.equal(state.deleted,1);
});

test("loss or cancellation before launch never opens the relay or leaks the order",async()=>{
  for(const reason of ["abort","lost","failure"]) {
    const {state,gpu,source}=fake();
    const cancel=new AbortController();
    const task=gpu.acquire({signal:cancel.signal,stage:()=>{}});
    await settle();
    if(reason==="abort") cancel.abort();
    if(reason==="lost") source.emit("exit",1);
    if(reason==="failure") source.stdout.write("failed\n");
    await assert.rejects(task);
    assert.throws(()=>gpu.launch());
    await gpu.release();
    assert.equal(state.orders,1);
    assert.equal(state.deleted,1);
    assert.deepEqual(state.commands,[]);
  }
});
