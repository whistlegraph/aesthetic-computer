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
          nativeCapabilities:["live-window-v1"], observation:{id:"seen",windowId:42,session}};
      } else {
        assert.equal(key,session);
        const req = JSON.parse(Buffer.from(token,"base64"));
        calls.push(req);
        frame = {live:req.waitMs === 42 ? "stale" : req.requestID, cursor,
          status:req.stop ? "stopped" : req.cursor ? "no-new-sample" : "baseline"};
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
  for (const invalid of [{observationId:"old"},{sessionId:"other"},{waitMs:1001},{cursor:"bad"}])
    assert.equal((await pull(invalid)).isError,true);
  assert.equal(calls.length,0);
  assert.equal((await pull()).content[0].type,"image");
  const next = await pull({cursor});
  assert.equal(next.content.length,1);
  assert.equal(JSON.parse(next.content[0].text).status,"no-new-sample");
  assert.equal(calls[1].cursor,cursor);
  assert.equal((await pull({waitMs:42})).isError,true);
  assert.equal(JSON.parse((await call("frame_live",{stop:true})).content[0].text).status,"stopped");
});
