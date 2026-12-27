import test from "node:test";
import assert from "node:assert/strict";
import {once} from "node:events";
import {createHash,randomBytes} from "node:crypto";
import {access,mkdtemp,readdir,readFile,rm,stat} from "node:fs/promises";
import {tmpdir} from "node:os";
import {join} from "node:path";
import {setTimeout as delay} from "node:timers/promises";
import WebSocket from "ws";
import {engineering,fleetWorker} from "../../aesel/src/libaesel.mjs";
import {Transcript} from "../../aesel/src/transcript.mjs";
import {createRaxServer} from "../server.mjs";
import {PROTOCOL} from "../world.mjs";
import {askRows} from "../hud-strips.mjs";

const digest = s=>createHash("sha256").update(s).digest("hex");
const key = ()=>randomBytes(32).toString("hex");
const patch = "diff --git a/example b/example\n";
async function until(fn) {
  for (let i=0;i<300;i++) {
    const value = await fn();
    if (value) return value;
    await delay(15);
  }
  assert.fail("Timed out waiting for work");
}
async function room(t) {
  const dir = await mkdtemp(join(tmpdir(),"aesel-remote-"));
  const token = key(), backup = key(), observer = key(), keys = new Map();
  for (const handle of ["amy","bo","jo"]) keys.set(handle,{handle,sub:"auth0|"+handle});
  const app = createRaxServer({prefix:"/rax",stateDir:dir,keeper:"amy",listHandles:async()=>[],
    sayFetch:async()=>({ok:false}),verifyIdentity:async k=>keys.get(k),
    fleet:{handles:["amy","bo"],workers:[{name:"box",sha256:digest(token),slots:2},
      {name:"backup",sha256:digest(backup),slots:1}],observer:digest(observer)}});
  await app.ready;
  app.server.listen(0,"127.0.0.1");
  await once(app.server,"listening");
  const host = "127.0.0.1:"+app.server.address().port;
  const base = "http://"+host, tabs=[], running=[];
  const fetchImpl = (url,init) => {
    assert.equal(init.redirect,"error");
    assert.equal(init.cache,"no-store");
    assert.match(url,/^https:\/\/aesthetic\.computer\/rax\/aesel\/(work|worker)$/);
    return fetch(base+new URL(url).pathname,init);
  };
  const call = (path,bearer,body,headers) => fetch(base+"/rax/aesel/"+path,{
    method:body===undefined?"GET":"POST",body:JSON.stringify(body),
    headers:{Authorization:"Bearer "+bearer,"Content-Type":"application/json",...headers}});
  const client = handle=>engineering({session:{token:async()=>handle},fetchImpl});
  const start = (work,options={}) => {
    const root = join(dir,"work"), slabHome = join(dir,"slab"), transcripts = join(dir,"logs");
    const worker = fleetWorker({root,slabHome,transcripts,token,slots:2,work,fetchImpl,...options});
    const done = worker.start();
    running.push(async()=>{worker.close(); await done;});
    return {root,slabHome,transcripts,worker,done};
  };
  const open = async handle => {
    const ws = new WebSocket("ws://"+host+"/rax/play?room=fleet&protocol="+PROTOCOL+"&account=1");
    const messages = [], send = data=>ws.send(JSON.stringify(data));
    ws.on("message",raw=>messages.push(JSON.parse(raw)));
    tabs.push(ws);
    await until(()=>messages.some(m=>m.type==="welcome"));
    send({type:"identity"});
    send({type:"account",accessToken:handle});
    await until(()=>messages.some(m=>m.type==="role" && m.seat>=0));
    return {messages,send,board:()=>messages.findLast(m=>m.type==="aesel-board")?.board,
      say:text=>send({type:"say",text,handle:"amy"})};
  };
  t.after(async()=>{
    for (const ws of tabs) ws.close();
    for (const finish of running) await finish();
    await app.close();
    await rm(dir,{recursive:true,force:true});
  });
  return {token,backup,observer,call,open,client,start,keys};
}

test("Rax and the AC prompt wake two slots immediately with private proxes and durable owner-only patches",async t=>{
  const {client,open,start,call,observer,keys} = await room(t);
  const amy = await open("amy"), bo = await open("bo");
  const release = Promise.withResolvers(), jobs = [];
  t.after(()=>release.resolve());
  const {slabHome,transcripts} = start(async job=>{
    jobs.push(job);
    await job.phase("reviewing");
    await Promise.race([release.promise,once(job.signal,"abort")]);
    await job.phase("testing");
    return {patch,base:"1".repeat(40),checks:3};
  });
  await until(async()=> (await client("amy").status()).board.online===2);
  const before = performance.now();
  const {ask} = await client("amy").submit("Private prompt change");
  bo.say("aesel Private Rax change");
  await until(()=>jobs.length===2);
  assert.ok(performance.now()-before<3000);
  const first = jobs.find(j=>j.project==="ac"), second = jobs.find(j=>j.project==="rax");
  assert.equal(first.thread,ask.thread);
  assert.equal(second.task,"Private Rax change");
  assert.equal(first.task,"Private prompt change");
  assert.notEqual(first.workspace,second.workspace);
  assert.notEqual(first.thread,second.thread);
  for (const job of jobs) {
    assert.equal((await stat(job.workspace)).mode & 0o777,0o700);
    const marker = JSON.parse(await readFile(join(slabHome,"state/active-prompts",job.thread),"utf8"));
    assert.equal(marker.private,true);
    assert.equal(marker.state,"working");
    assert.doesNotMatch(JSON.stringify(marker),/Private |auth0|Bearer/);
  }
  await until(()=>amy.board()?.asks[0]?.status==="reviewing" && bo.board()?.asks[0]?.status==="reviewing");
  assert.equal(amy.board().asks[0].prox,first.prox);
  assert.equal(bo.board().asks[0].prox,second.prox);
  assert.equal(bo.board().asks[0].project,"rax");
  const parts = askRows(bo.board(),300,t=>t.length*5).flatMap(r=>r.parts.map(p=>p.t));
  assert.ok(parts.includes("RAX "+second.prox));
  assert.doesNotMatch(JSON.stringify([...amy.messages,...bo.messages]),/Private Rax|Private prompt|auth0\||diff --git|nextLease/);
  const demand = await (await call("worker",observer,{op:"demand"})).json();
  assert.deepEqual(demand,{active:2,waiting:0,runnable:0,oldest:null,online:2});
  assert.deepEqual((await (await call("queue","amy")).json()).asks,[]);
  await assert.rejects(client("bo").cancel(ask.id),{status:404});
  release.resolve();
  await until(()=>bo.board()?.asks[0]?.status==="ready" && amy.board()?.asks[0]?.status==="ready");
  assert.equal((await client("amy").patch(ask.id.slice(0,6))).patch,patch);
  await assert.rejects(client("bo").patch(ask.id),{status:404});
  keys.set("new-amy",{sub:"auth0|different",handle:"amy"});
  await assert.rejects(client("new-amy").patch(ask.id),{status:404});
  await until(async()=>!(await readdir(join(slabHome,"state/active-prompts"))).length);
  for (const job of jobs) {
    await assert.rejects(access(job.workspace),{code:"ENOENT"});
    const events = Transcript.read(job.thread,transcripts);
    assert.deepEqual(events.map(e=>e.status),["working","reviewing","testing","ready"]);
    assert.doesNotMatch(JSON.stringify(events),/Private |auth0|diff --git/);
  }
  const {ask:follow} = await client("amy").follow(ask.id,"And the lower row");
  assert.equal(follow.thread,ask.thread);
  await until(()=>jobs.length===3);
  assert.equal(jobs[2].reference,"Private prompt change");
  assert.deepEqual(jobs[2].previous,{base:"1".repeat(40),patch});
});

test("only the keeper's own session releases a reviewed patch, and both HUDs follow it live",async t=>{
  const {client,open,start,call,token} = await room(t);
  const amy = await open("amy"), bo = await open("bo");
  start(async job=>{
    await job.phase("reviewing");
    await job.phase("testing");
    return {patch,base:"1".repeat(40),checks:3};
  });
  await until(async()=> (await client("amy").status()).board.online===2);
  const {ask} = await client("amy").submit("Keeper change",{project:"rax"});
  const {ask:other} = await client("bo").submit("Sponsored change");
  await until(()=>amy.board()?.asks[0]?.status==="ready" && bo.board()?.asks[0]?.status==="ready");
  // A sponsored handle, a worker key and a page on another origin cannot publish.
  await assert.rejects(client("bo").release.next(),{status:403});
  assert.equal((await call("work",token,{release:{phase:"next"}})).status,401);
  assert.equal((await call("work","amy",{release:{phase:"next"}},{origin:"https://bad.example"})).status,403);
  assert.equal((await call("worker",token,{op:"report",slot:0,id:ask.id,lease:"0".repeat(48),status:"live"})).status,409);
  assert.deepEqual(await client("amy").release.next(["ac"]),{});
  const job = await client("amy").release.next();
  assert.deepEqual([job.ask.id,job.ask.status,job.task,job.patch],[ask.id,"deploying","Keeper change",patch]);
  await until(()=>amy.board()?.asks[0]?.status==="deploying");
  assert.equal(amy.board().active,1);
  await assert.rejects(client("amy").release.live(other.id),{status:404});
  assert.equal((await client("amy").release.live(ask.id)).ask.status,"live");
  await until(()=>amy.board()?.asks[0]?.status==="live");
  assert.ok(askRows(amy.board(),300,t=>t.length*5).flatMap(r=>r.parts.map(p=>p.t)).includes("live"));
  assert.equal(bo.board().asks[0].status,"ready");
  assert.equal((await client("bo").patch(other.id)).patch,patch);
  assert.doesNotMatch(JSON.stringify([...amy.messages,...bo.messages]),/Keeper change|Sponsored change|diff --git/);
});

test("browser and worker roles cannot be exchanged and a payload cannot choose the owner",async t=>{
  const {call,token,observer,client} = await room(t);
  const req = {line:"ac one change",request:key().slice(0,32),owner:"bo",role:"keeper"};
  assert.equal((await call("work","fake",req)).status,401);
  assert.equal((await call("work","jo",req)).status,403);
  assert.equal((await call("work",token,req)).status,401);
  assert.equal((await call("work","amy",req,{origin:"https://bad.example"})).status,403);
  const r = await call("work","amy",req);
  assert.equal(r.status,201);
  assert.match(r.headers.get("cache-control"),/no-store/);
  assert.equal((await client("bo").status()).board.waiting,0);
  assert.equal((await client("amy").status()).board.waiting,1);
  for (const wrong of ["amy","bo",observer]) assert.equal((await call("worker",wrong,{op:"take",slot:0})).status,403);
  assert.equal((await call("worker",token,{op:"take",slot:0},{origin:"https://aesthetic.computer"})).status,403);
  assert.equal((await call("worker",token,{op:"take",slot:2})).status,400);
  const {job} = await (await call("worker",token,{op:"take",slot:0})).json();
  assert.doesNotMatch(JSON.stringify(job),/owner|amy|auth0|Bearer|role/);
  assert.equal((await call("worker",token,{op:"report",slot:0,...job,status:"live"})).status,400);
  await client("amy").cancel(job.id);
  assert.equal((await call("worker",token,{op:"report",slot:0,...job,status:"testing"})).status,409);
  assert.equal((await client("amy").status(job.id)).ask.status,"cancelled");
});

test("a host below its disk reserve leaves the first attempt for a healthy slot",async t=>{
  const {client,start,backup} = await room(t);
  const blocked=Promise.withResolvers();
  const {root,worker,done}=start(()=>assert.fail("no work on a full host"),{
    reserveBytes:Number.MAX_SAFE_INTEGER,slots:1,log:()=>blocked.resolve(),
  });
  const {ask}=await client("amy").submit("Check one button");
  await blocked.promise;
  const {board}=await client("amy").status();
  assert.equal(board.online,0);
  assert.equal(board.asks[0].attempt,0);
  assert.deepEqual(await readdir(root),[]);
  worker.close();
  await done;
  start(async job=>{
    await job.phase("reviewing");
    await job.phase("testing");
    return {patch,base:"a".repeat(40),checks:4};
  },{slots:1,token:backup});
  await until(async()=> (await client("amy").status(ask.id)).ask.status==="ready");
  assert.equal((await client("amy").status(ask.id)).ask.attempt,1);
});

test("capacity lost during a long poll returns the thread before a provider call",async t=>{
  const {client,start} = await room(t);
  let calls=0,healthy=true;
  const {root}=start(()=>{calls++;},{slots:1,admit:async()=>healthy});
  await until(async()=> (await client("amy").status()).board.online===1);
  healthy=false;
  const {ask}=await client("amy").submit("Check the prompt");
  await until(async()=>{
    const {board}=await client("amy").status();
    return !board.online && board.waiting===1 && board.asks[0].attempt===1;
  });
  assert.equal((await client("amy").status(ask.id)).ask.status,"queued");
  assert.equal(calls,0);
  await until(async()=>!(await readdir(root)).length);
});

test("a failed runner releases its slot, removes its scratch tree and keeps diagnostics private",async t=>{
  const {client,start} = await room(t);
  let path;
  const logs = [];
  start(async ({workspace})=>{
    path = workspace;
    throw Object.assign(Error("Private diagnostic"),{reason:"Private error"});
  },{slots:1,log:(...args)=>logs.push(args)});
  const {ask} = await client("amy").submit("one ask");
  const status = await until(async()=>{
    const result = await client("amy").status(ask.id);
    return result.ask.status==="failed" && result;
  });
  assert.equal(status.ask.reason,"interrupted");
  assert.doesNotMatch(JSON.stringify({logs,status}),/Private|one ask/);
  await until(()=>access(path).then(()=>false,()=>true));
});

test("shutdown hands the same private thread to a fresh workspace without a lease timeout",async t=>{
  const {start,client} = await room(t);
  const began = Promise.withResolvers();
  const first = start(async job=>{
    began.resolve(job);
    await once(job.signal,"abort");
    job.signal.throwIfAborted();
  },{slots:1});
  const {ask} = await client("amy").submit("Change one button");
  const old = await began.promise;
  first.worker.close();
  await first.done;
  assert.equal((await client("amy").status(ask.id)).ask.status,"queued");
  await assert.rejects(access(old.workspace),{code:"ENOENT"});
  assert.deepEqual(await readdir(join(first.slabHome,"state/active-prompts")),[]);
  let next;
  start(async job=>{
    next = job;
    await job.phase("reviewing");
    await job.phase("testing");
    return {patch,base:"f".repeat(40),checks:2};
  },{slots:1});
  await until(async()=> (await client("amy").status(ask.id)).ask.status==="ready");
  assert.equal(next.thread,old.thread);
  assert.equal(next.prox,old.prox);
  assert.notEqual(next.workspace,old.workspace);
  assert.equal((await client("amy").status(ask.id)).ask.attempt,2);
});

for (const reason of ["login","capacity"]) {
  test("a host with a "+reason+" failure yields the same thread to the next healthy host",async t=>{
    const {token,backup,client,call,start} = await room(t);
    const unavailable = [], attempts = [];
    start(async job=>{
      attempts.push(job.thread);
      throw Object.assign(Error("host diagnostic"),{reason});
    },{unavailable:state=>unavailable.push(state)});
    const {ask} = await client("amy").submit("One change");
    await until(async()=>{
      const {board} = await client("amy").status();
      return unavailable.length && board.waiting===1 && !board.online;
    });
    assert.equal((await call("worker",token,{op:"take",slot:1})).status,503);
    start(async job=>{
      attempts.push(job.thread);
      await job.phase("reviewing");
      await job.phase("testing");
      return {patch,base:"a".repeat(40),checks:4};
    },{slots:1,token:backup});
    await until(async()=> (await client("amy").status(ask.id)).ask.status==="ready");
    assert.deepEqual(unavailable,[reason]);
    assert.deepEqual(attempts,[ask.thread,ask.thread]);
  });
}

test("a bad configuration leaves the game available and the fleet closed",async t=>{
  const dir = await mkdtemp(join(tmpdir(),"aesel-off-"));
  const app=createRaxServer({prefix:"/rax",stateDir:dir,fleet:"invalid",listHandles:async()=>[]});
  t.after(async()=>{await app.close(); await rm(dir,{force:true,recursive:true});});
  await app.ready;
  app.server.listen(0,"127.0.0.1");
  await once(app.server,"listening");
  const base="http://127.0.0.1:"+app.server.address().port+"/rax";
  assert.equal((await fetch(base+"/health")).status,200);
  for (const path of ["work","worker"]) {
    const res = await fetch(base+"/aesel/"+path,{method:"POST",body:"{}"});
    assert.equal(res.status,503);
    assert.equal((await res.json()).disabled,true);
  }
  await assert.rejects(access(join(dir,"aesel-work")),{code:"ENOENT"});
});
