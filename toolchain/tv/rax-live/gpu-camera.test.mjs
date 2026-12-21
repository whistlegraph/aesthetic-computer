import test from "node:test";
import assert from "node:assert/strict";
import { EventEmitter } from "node:events";
import { PassThrough } from "node:stream";
import { setImmediate as settle } from "node:timers/promises";
import { bridgeCamera } from "./gpu-camera.mjs";

const header = Buffer.from("464c56010500000009","hex");
const active = {type:"lease",present:true,live:false};
function terminal() {
  const parts = [];
  const stream = Object.assign(new EventEmitter(),{
    stdin:new PassThrough(), stdout:new PassThrough(), stderr:new PassThrough(), killed:0,
    kill() { this.killed++; },
    read:()=>Buffer.concat(parts),
    line:data => stream.stderr.write("rax " + JSON.stringify(data) + "\n"),
  });
  stream.stdin.on("data",part => parts.push(part));
  return stream;
}
function rig(studio=false) {
  const gpu = terminal(), output = terminal(), messages = [], signatures = [];
  const state = {relays:0,now:0};
  const camera = bridgeCamera(gpu,{
    studio,
    relay:()=>{state.relays++;return output;},
    sign:async (...args)=>{signatures.push(args);return "test proof";},now:()=>state.now,
  });
  camera.on("message",m=>messages.push(m));
  return {camera,gpu,output,messages,signatures,state};
}

test("the studio GPU learns only platforms confirmed by its own relay",async()=>{
  assert.throws(()=>bridgeCamera(terminal(),{studio:true}));
  const {camera,gpu,output}=rig(true);
  const pulse=()=>camera.send({type:"lease",present:true,live:true,platforms:["twitch"]});
  pulse();
  gpu.line({type:"public",platforms:["tiktok"]});
  // A studio camera sends both pictures in Matroska, never a single FLV.
  gpu.stdout.write(Buffer.from("1a45dfa3","hex"));
  await settle();
  output.stdout.write("rax video\n");
  await settle();
  pulse();
  for(const label of ["youtube private","tiktok youtube","twitch youtube tiktok","twitch youtube tiktok instagram",""]) {
    output.stdout.write("public "+label+"\n");
    await settle();
    pulse();
  }
  const rows=gpu.read().toString().trim().split("\n").map(row=>JSON.parse(row));
  assert.deepEqual(rows.map(row=>row.platforms),[[],[],[],["youtube","tiktok"],["youtube","tiktok","twitch"],["youtube","tiktok","twitch","instagram"],[]]);
  assert.deepEqual(rows.map(row=>row.live),[false,false,false,true,true,true,false]);
  camera.stop();
});

test("a studio handoff can report destinations before the video acknowledgement",async()=>{
  const {camera,gpu,output,messages}=rig(true);
  const pulse=()=>camera.send({type:"lease",present:true,live:true});
  pulse();
  gpu.stdout.write(Buffer.from("1a45dfa3","hex"));
  await settle();
  output.stdout.write("public tiktok\npublic tiktok twitch\n");
  await settle();
  pulse();
  assert.ok(camera.connected);
  assert.deepEqual(messages,[]);
  output.stdout.write("rax video\nrax video\n");
  await settle();
  pulse();
  assert.deepEqual(messages,[{type:"feeding"}]);
  const rows=gpu.read().toString().trim().split("\n").map(row=>JSON.parse(row));
  assert.deepEqual(rows.map(row=>row.live),[false,false,true]);
  assert.deepEqual(rows.map(row=>row.platforms),[[],[],["tiktok","twitch"]]);
  camera.stop();
});

test("an unexpected or stale first relay receipt cannot promote a camera",async()=>{
  for (const [studio,line,age] of [[true,"public private",0],[false,"public twitch",0],
      [true,"public tiktok\nrax video",4100]]) {
    const {camera,gpu,output,state,messages}=rig(studio);
    camera.send(active);
    gpu.stdout.write(studio ? Buffer.from("1a45dfa3","hex") : header);
    await settle();
    state.now+=age;
    output.stdout.write(line+"\n");
    await settle();
    assert.equal(camera.connected,false);
    assert.deepEqual(messages,[]);
  }
});

test("a studio camera that sends a single FLV picture never reaches the relay",async()=>{
  const {camera,gpu,state}=rig(true);
  const exit=new Promise(done=>camera.once("exit",done));
  camera.send({type:"lease",present:true,live:true});
  gpu.stdout.write(header);
  assert.equal(await exit,1);
  assert.equal(state.relays,0);
});

test("only the relay can acknowledge video, and the operator passes FLV bytes unchanged", async () => {
  const {camera,gpu,output,messages,state} = rig();
  camera.send(active);
  gpu.line({type:"feeding"});
  gpu.line({type:"encoding",payload:"discard"});
  gpu.stdout.write(header.subarray(0,5));
  await settle();
  assert.equal(state.relays,0);
  gpu.stdout.write(header.subarray(5));
  gpu.stdout.write("body");
  await settle();
  assert.equal(state.relays,1);
  assert.deepEqual(messages,[{type:"encoding"}]);
  assert.deepEqual(output.read(),Buffer.concat([header,Buffer.from("body")]));
  output.stdout.write("rax video\nrax video\n");
  await settle();
  assert.deepEqual(messages,[{type:"encoding"},{type:"feeding"}]);
  output.emit("exit",1);
  assert.equal(camera.connected,false);
  assert.equal(gpu.killed,1);
  camera.stop();
  assert.equal(output.killed,1);
});

test("a lost lease, malformed header or canceled boot never opens the relay", async () => {
  for (const reason of ["old","bad","stop","missing"]) {
    const {camera,gpu,state} = rig();
    camera.send({...active,present:reason !== "missing"});
    if (reason === "old") state.now += 4300;
    if (reason === "stop") camera.stop();
    gpu.stdout.write(reason === "bad" ? Buffer.alloc(9) : header);
    await settle();
    assert.equal(state.relays,0);
    assert.equal(camera.connected,false);
  }
});

test("worker receives a spectator proof only and cannot promote itself to the controller",async () => {
  const {camera,gpu,messages,signatures} = rig();
  const nonce = "c".repeat(48);
  gpu.line({type:"challenge",nonce});
  camera.send({...active,secret:"private"});
  gpu.line({type:"challenge",nonce:"invalid"});
  gpu.line({type:"challenge",nonce,domain:"tv-control"});
  gpu.line({type:"challenge",nonce});
  gpu.line({type:"chat",state:"both"});
  gpu.line({type:"chat",state:"incoming",other:"discard"});
  await settle();
  assert.deepEqual(signatures,[[nonce,"tiktok"]]);
  assert.deepEqual(gpu.read().toString().trim().split("\n").map(line=>JSON.parse(line)),[
    active,{type:"proof",nonce,proof:"test proof"},
  ]);
  assert.deepEqual(messages,[{type:"chat",state:"incoming"}]);
  camera.stop();
});

test("the GPU reports only bounded, content-free camera health",async () => {
  const {camera,gpu,messages} = rig();
  for(const fps of [31,-1,1.2,"30"]) gpu.line({type:"quality",fps,audio:"ok"});
  gpu.line({type:"quality",fps:30,audio:"private"});
  gpu.line({type:"quality",fps:27,audio:"gap",key:"discard"});
  await settle();
  assert.deepEqual(messages,[{type:"quality",fps:27,audio:"gap"}]);
  camera.stop();
});

test("Jasellite can sign before handoff and only send chat on a fresh public lease", async () => {
  const {camera,gpu,output,state,signatures,messages} = rig();
  const host = {user:"whistlegraph",text:"radio",hostId:"6747493538319287301",commentId:"1234567891234567890"};
  const row = {type:"comment",...host};
  camera.send(active);
  camera.comment(host);
  gpu.line({type:"challenge",nonce:"b".repeat(48)});
  await settle();
  assert.deepEqual(signatures,[["b".repeat(48),"tiktok"]]);
  assert.equal(state.relays,0);
  gpu.stdout.write(header);
  await settle();
  output.stdout.write("rax video\n");
  await settle();
  const online = {...active,live:true};
  camera.send(online);
  camera.comment({...host,private:"exclude",platforms:["youtube"]});
  camera.comment({...host,join:true});
  camera.comment({...host,user:"z".repeat(129)});
  camera.comment({...host,text:"z".repeat(281)});
  state.now += 4001;
  camera.comment(host);
  camera.send(active);
  camera.comment(host);
  gpu.line({type:"receipt",kind:"host",text:"exclude"});
  gpu.line({type:"receipt",kind:"invalid"});
  await settle();
  assert.deepEqual(gpu.read().toString().trim().split("\n").map(JSON.parse), [
    active, {type:"proof",nonce:"b".repeat(48),proof:"test proof"}, online, row,
    {type:"comment",user:host.user,text:"+1 👋",join:true},active,
  ]);
  assert.deepEqual(messages,[{type:"feeding"},{type:"receipt",kind:"host"}]);
  camera.stop();
});
