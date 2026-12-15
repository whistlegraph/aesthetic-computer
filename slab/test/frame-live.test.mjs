import test from "node:test";
import assert from "node:assert/strict";
import net from "node:net";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { createInterface } from "node:readline";
import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { join } from "node:path";

test("frame_live binds a window and session, acknowledges deltas and refuses crossed replies", async t => {
  const root = await mkdtemp("/tmp/slab-live-");
  const state = join(root, ".local/share/slab/state");
  await mkdir(state, {recursive:true});
  const calls = [];
  let session;
  const cursor = "00000000-0000-0000-0000-000000000000:1234";
  const server = net.createServer(socket => {
    socket.once("data", line => {
      const {id,mode} = JSON.parse(line);
      const key = mode.match(/session=(\w+)/)[1];
      const token = mode.match(/live=(\S+)/)?.[1];
      let frame, bytes = Buffer.alloc(0);
      if (!token) {
        session = key;
        frame = {capture:"ok",capture_scope:"window",crop:{x:1,y:2,w:100,h:80},
          nativeCapabilities:["live-window-v1","live-rate-v1"], observation:{id:"seen",windowId:42,session}};
      } else {
        assert.equal(key,session);
        const req = JSON.parse(Buffer.from(token,"base64"));
        calls.push(req);
        frame = {live:req.waitMs === 42 ? "stale" : req.requestID, cursor,
          status:req.stop ? "stopped" : req.cursor ? "no-new-sample" : "baseline"};
        if (req.waitMs === 43) Object.assign(frame,{status:"changed",baseCursor:"lost"});
        if (frame.status === "baseline") bytes = Buffer.from([255,216,255,217]);
      }
      const result = Buffer.from(JSON.stringify({id,frame}));
      const header = Buffer.alloc(12);
      header.write("ACF2");
      header.writeUInt32BE(result.length,4);
      header.writeUInt32BE(bytes.length,8);
      socket.end(Buffer.concat([header,result,bytes]));
    });
  });
  server.listen(join(state,"frame-native.sock"));
  await once(server,"listening");
  const child = spawn(process.execPath,["slab/bin/frame-mcp.mjs"],{
    env:{HOME:root, PATH:process.env.PATH},stdio:["pipe","pipe","pipe"],
  });
  t.after(async()=>{child.kill();server.close();await rm(root,{recursive:true,force:true});});
  const lines = createInterface({input:child.stdout})[Symbol.asyncIterator]();
  let id=0;
  async function call(name, args={}) {
    child.stdin.write(JSON.stringify({id:++id,jsonrpc:"2.0",method:"tools/call",params:{
      name,arguments:{machine:"local",sessionId:"test",...args},
    }})+"\n");
    return JSON.parse((await lines.next()).value).result;
  }
  assert.equal((await call("frame")).isError,undefined);
  const pull = args => call("frame_live",{observationId:"seen",...args});
  for (const invalid of [{fps:0},{fps:60.1},{fps:61},{fps:"60"},{observationId:"old"},{sessionId:"other"},{waitMs:1001},{cursor:"bad"}])
    assert.equal((await pull(invalid)).isError,true);
  assert.equal(calls.length,0);
  assert.equal((await pull({fps:60})).content[0].type,"image");
  assert.equal(calls[0].fps,60);
  const next = await pull({cursor});
  assert.equal(next.content.length,1);
  assert.equal(JSON.parse(next.content[0].text).status,"no-new-sample");
  assert.equal(calls[1].cursor,cursor);
  assert.equal((await pull({waitMs:42})).isError,true);
  assert.equal((await pull({cursor,waitMs:43})).isError,true);
  assert.equal(JSON.parse((await call("frame_live",{stop:true})).content[0].text).status,"stopped");
});

test("live relay reuses one channel, isolates requests and never repeats lost reads", {timeout:8000}, async t => {
  const { remoteLiveRead } = await import("../lib/frame-live-link.mjs");
  const { writeFile, readFile } = await import("node:fs/promises");
  const { randomUUID } = await import("node:crypto");
  const root = await mkdtemp("/tmp/frame-relay-");
  const state = join(root,".local/share/slab/state");
  await mkdir(state,{recursive:true});
  const savedPath = process.env.PATH;
  t.after(async () => { process.env.PATH=savedPath; await rm(root,{recursive:true,force:true}); });
  const audit = join(root,"calls");
  const image = Buffer.alloc(180000,99);
  const seen = [];
  const server = net.createServer(socket => {
    socket.once("data", line => {
      const {id,mode}=JSON.parse(line);
      assert.match(mode,/^session=fixture live=[A-Za-z0-9+/=]+$/);
      const live=JSON.parse(Buffer.from(mode.split("live=")[1],"base64"));
      seen.push(live);
      const json=Buffer.from(JSON.stringify({id,frame:{live:live.requestID}}));
      const header=Buffer.alloc(12);
      header.write("ACF2");
      header.writeUInt32BE(json.length,4);
      header.writeUInt32BE(image.length,8);
      socket.end(Buffer.concat([header,json,image]));
    });
  });
  server.listen(join(state,"frame-native.sock"));
  await once(server,"listening");
  t.after(()=>server.close());
  await writeFile(join(root,"ssh"),`#!/bin/bash
echo "$$" >> "${audit}"
if [[ "$*" == *"lost-peer"* ]]; then read -r line; exit 1; fi
export HOME="${root}"
exec "${process.execPath}" "${process.cwd()}/slab/bin/frame.mjs" live-relay
`,{mode:0o755});
  process.env.PATH=root+":"+savedPath;
  const request=(host,stop=false)=>remoteLiveRead(host,"fixture",{requestID:randomUUID(),observationId:"window",fps:60,stop,waitMs:0});
  const first=request("fixture");
  await assert.rejects(request("fixture"),/already pending/);
  assert.deepEqual((await first).jpg,image);
  const last=await request("fixture",true);
  assert.equal(JSON.parse(last.json).live,seen[1].requestID);
  assert.equal(seen.length,2);
  assert.equal(seen[0].fps,60);
  await assert.rejects(request("lost-peer"),/channel lost/);
  assert.equal((await readFile(audit,"utf8")).trim().split("\n").length,2);
});

test("high-rate sessions negotiate after the baseline and stay on SSH when setup fails", {timeout:8000}, async t => {
  const { writeFile, readFile, copyFile } = await import("node:fs/promises");
  const { randomUUID } = await import("node:crypto");
  const root = await mkdtemp("/tmp/slab-live-upgrade-");
  const savedPath = process.env.PATH, savedPreference = process.env.SLAB_FRAME_QUIC;
  t.after(async () => {
    process.env.PATH = savedPath;
    if (savedPreference === undefined) delete process.env.SLAB_FRAME_QUIC;
    else process.env.SLAB_FRAME_QUIC = savedPreference;
    await rm(root,{recursive:true,force:true});
  });
  await mkdir(join(root,"bin"));
  await mkdir(join(root,"lib"));
  for (const file of ["frame-live-link","frame-socket","computer-use-lease"]) {
    await copyFile("slab/lib/"+file+".mjs",join(root,"lib",file+".mjs"));
  }
  const audit = join(root,"requests");
  await writeFile(join(root,"ssh"),`#!${process.execPath}
const {createInterface}=require("node:readline");
const {appendFileSync}=require("node:fs");
createInterface({input:process.stdin}).on("line",line=>{
  const {live,transport}=JSON.parse(line);
  appendFileSync("${audit}",(transport||"ssh")+"\\n");
  const frame={live:live.requestID,status:live.stop?"stopped":"baseline"};
  const offer=transport==="offer"?{Token:"private"}:undefined;
  const json=Buffer.from(JSON.stringify({id:live.requestID,frame,offer}));
  const h=Buffer.alloc(12);
  h.write("ACF2");
  h.writeUInt32BE(json.length,4);
  process.stdout.write(Buffer.concat([h,json]));
});
`,{mode:0o755});
  // A receiver that cannot establish the UDP connection.
  await writeFile(join(root,"bin/frame-quic"),"#!/bin/sh\nread -r offer\nexit 1\n",{mode:0o755});
  process.env.PATH = root + ":" + savedPath;
  process.env.SLAB_FRAME_QUIC = "1";
  const {remoteLiveRead} = await import(join(root,"lib/frame-live-link.mjs"));
  const read = async (fps,stop=false) => {
    const live={requestID:randomUUID(),observationId:"fixture",fps,stop,waitMs:0};
    const {json}=await remoteLiveRead("fixture","fixture",live);
    assert.equal(JSON.parse(json).transport,"ssh");
    assert.equal(JSON.parse(json).live,live.requestID);
    assert.doesNotMatch(json,/private|Token|offer/);
  };
  await read(12);
  await read(60);
  await read(60);
  await read(12);
  process.env.SLAB_FRAME_QUIC = "0";
  await read(60);
  await read(undefined,true);
  assert.equal(await readFile(audit,"utf8"),"ssh\noffer\nssh\nrelease\nssh\nssh\n");
});
