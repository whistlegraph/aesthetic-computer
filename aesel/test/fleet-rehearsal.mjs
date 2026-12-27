// Operator smoke test for a Linux worker. Uses only loopback, a disposable
// coordinator and two scripted answers. Runs the real isolated test helper.
import assert from "node:assert/strict";
import {createHash,randomBytes} from "node:crypto";
import {once} from "node:events";
import {mkdtemp,readdir,rm} from "node:fs/promises";
import {createServer} from "node:http";
import {tmpdir} from "node:os";
import {join} from "node:path";
import {setTimeout as delay} from "node:timers/promises";
import {askFleet} from "../../rax/ask-fleet.mjs";
import {engineering,fleetWorker} from "../src/fleet.mjs";
import {isolatedCheck,loadSnapshot,projectWorker} from "../bin/fleet-project.mjs";
import {probeSandbox} from "../bin/fleet-worker.mjs";

export async function rehearse(file,check=isolatedCheck) {
  const pack = await loadSnapshot(file);
  await probeSandbox(check,pack);
  const test = "tests/reporter.test.mjs";
  for (const code of [
    'test("ERR_ASSERTION",()=>{throw Error("ERR_ASSERTION")});',
    'test("a",()=>assert.fail());test("b",()=>{throw Error("infrastructure")});',
    'test("a",()=>assert.fail());test.skip("b",()=>{});',
  ]) {
    const source = 'import test from "node:test";import assert from "node:assert/strict";\n'+code;
    assert.equal(await check({project:"ac",test,changed:[test],sources:[[test,source]]},
      AbortSignal.timeout(55000)),"inconclusive");
  }
  const token = randomBytes(32).toString("hex");
  const sha256 = createHash("sha256").update(token).digest("hex");
  const dir = await mkdtemp(join(tmpdir(),"fleet-probe-"));
  const identities = ["one","two"];
  const fleet = askFleet({config:{handles:identities,workers:[{name:"test",sha256,slots:2}]},
    stateDir:dir,connections:[],handleOf:a=>a.handle,
    verify:async key=>identities.includes(key)?{sub:key,handle:key}:null});
  const server = createServer((req,res)=>fleet.http(req.url.slice(4),req,res));
  let service,done;
  const fetchImpl = (url,opts)=>fetch("http://127.0.0.1:"+server.address().port+new URL(url).pathname,opts);
  const clients = identities.map(id=>engineering({session:{token:async()=>id},fetchImpl}));
  const root = join(dir,"work");
  const started = [],marks = [];
  const ready = Promise.withResolvers();
  const answer = body=>({text:JSON.stringify(body)});
  const turn = async ({content,tools,call,signal})=>{
    if (content.patch) return answer({approve:true,reason:""});
    const ac = tools[0].name==="ac_search";
    const file = ac?"public/aesthetic.computer/lib/prompt-layout.mjs":"radio-field.mjs";
    const name = ac?"HUD_TEXT_INSET_Y":"RADIO_RADIUS";
    const dest = ac?"tests/prompt-smoke.test.mjs":"test/radio-smoke.test.mjs";
    const text = call(tools[1].name,{file,start:1,end:8});
    const before = new RegExp(name+" = [0-9.]+;").exec(text)?.[0];
    assert.ok(before);
    await Promise.race([ready.promise,once(signal,"abort"),delay(5000,null,{ref:false})]);
    return answer({edits:[
      {file,before,after:name+" = 11;"},
      {file:dest,before:"",after:'import test from "node:test";\nimport assert from "node:assert/strict";\nimport {'+
        name+'} from "../'+file+'";\ntest("change",()=>assert.equal('+name+',11));\n'},
    ]});
  };
  const work = projectWorker({pack,turn,check});
  const timeout = AbortSignal.timeout(120000);
  try {
    server.listen(0,"127.0.0.1");
    await once(server,"listening");
    let start;
    service = fleetWorker({token,slots:2,root,slabHome:join(dir,"slab"),transcripts:join(dir,"logs"),fetchImpl,
      work:job=>{
        started.push({project:job.project,ms:Math.round(performance.now()-start),workspace:job.workspace,thread:job.thread});
        if (started.length===2) ready.resolve();
        return work(job);
      },log:(slot,prox,status)=>marks.push({slot,prox,status})});
    done = service.start();
    while ((await clients[0].status()).board.online!==2) await delay(25,null,{signal:timeout});
    start = performance.now();
    const submissions = await Promise.all(clients.map((client,i)=>client.submit("Check the worker",{project:i?"rax":"ac"})));
    const results = await Promise.all(clients.map(async (client,i)=>{
      const {id} = submissions[i].ask;
      for (;;) {
        await delay(50,null,{signal:timeout});
        const {ask} = await client.status(id);
        if (ask.status==="failed") throw Error(ask.project+" failed: "+ask.reason);
        if (ask.status!=="ready") continue;
        const {patch} = await client.patch(id);
        assert.ok(patch.startsWith("diff --git a/"+(i?"rax":"system")+"/"));
        assert.equal(ask.checks,4);
        assert.equal(ask.base,pack.base);
        return ask;
      }
    }));
    assert.equal(started.length,2);
    assert.notEqual(started[0].workspace,started[1].workspace);
    assert.notEqual(started[0].thread,started[1].thread);
    assert.notEqual(results[0].thread,results[1].thread);
    await assert.rejects(clients[0].patch(results[1].id),{status:404});
    service.close();
    await done;
    assert.deepEqual(await readdir(root),[]);
    for (const slot of [0,1]) assert.deepEqual(marks.filter(m=>m.slot===slot).map(m=>m.status),
      ["working","reviewing","testing","ready"]);
    return {dispatch:started.map(({project,ms})=>({project,ms})),elapsedMs:Math.round(performance.now()-start),
      checks:results.map(r=>r.checks),clean:true};
  } finally {
    service?.close();
    await done?.catch(()=>{});
    await fleet.close();
    server.closeAllConnections();
    server.close();
    await rm(dir,{recursive:true,force:true});
  }
}

if (import.meta.main) console.log(await rehearse(process.argv[2]));
