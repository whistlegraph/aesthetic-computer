import test from "node:test";
import assert from "node:assert/strict";
import {createHash} from "node:crypto";
import {dashboardReport} from "../src/dashboard-report.mjs";
import {metricsHTML} from "../src/metrics-view.mjs";
import {createHandler} from "../../system/netlify/functions/aesel-harness-metrics.mjs";

function snapshot(until = Date.now()) {
  return {schema:1,window:{from:new Date(until-7*86400000).toISOString(),until:new Date(until).toISOString()},
    totals:{turns:3,completed:2,tokens:123,turnsWithTokens:1,turnsWithUSD:0,reportedUSD:0,
      submitToFinish:{samples:1,p50Ms:21,p95Ms:21}},
    coverage:{sessionsWithTurns:2,turnsWithPartialUSD:0,detailedToolCalls:0,legacyToolCalls:0,privateSkipped:1},
    byTool:[],byVersion:{},leadingCommands:{git:1,"private-command":1},prompt:"secret"};
}
test("only dashboard fields survive collection and ingestion",()=>{
  const report=dashboardReport(snapshot());
  assert.doesNotMatch(JSON.stringify(report),/private-command|secret/);
  assert.deepEqual(dashboardReport(report),report);
  assert.match(metricsHTML(report),/Reported cost/);
  assert.throws(()=>dashboardReport({...report,byTool:[{tool:"raw text"}]}));
});

test("the authenticated subject controls reads and writes; late uploads preserve the newer report",async()=>{
  const rows=new Map();
  const collection={
    async findOne(q){return rows.get(q._id);},
    async updateOne(q,update,opts){
      const last=rows.get(q._id);
      if(last && last.report.window.until>q["report.window.until"].$lte) {
        if(opts?.upsert) throw Object.assign(Error(),{code:11000});
      } else if(last || opts?.upsert) rows.set(q._id,update.$set);
    },
  };
  const handler=createHandler({authorize:async h=>h.authorization && {sub:h.authorization},
    connect:async()=>({db:{collection:()=>collection}})});
  const req=(method,user,body)=>handler({httpMethod:method,headers:{authorization:user},body:JSON.stringify(body)});
  const destination=createHash("sha256").update("alice").digest("hex");
  const latest=snapshot();
  assert.equal((await req("GET")).statusCode,401);
  assert.equal((await req("POST","bob",{destination,report:latest})).statusCode,403);
  assert.equal((await req("POST","alice",{destination,report:latest})).statusCode,200);
  assert.equal((await req("POST","alice",{destination,report:snapshot(Date.now()-86400000)})).statusCode,200);
  assert.equal(JSON.parse((await req("GET","bob")).body).report,null);
  assert.equal(JSON.parse((await req("GET","alice")).body).report.window.until,latest.window.until);
  assert.equal((await handler({httpMethod:"GET",headers:{authorization:"bob"},queryStringParameters:{owner:"alice"}})).statusCode,400);
});

test("live rows follow an open turn through receipts and completion and scope by account and privacy", async t=>{
  const {mkdtempSync,writeFileSync,appendFileSync,mkdirSync,rmSync}=await import("node:fs");
  const {tmpdir}=await import("node:os"),{join}=await import("node:path");
  const {weekSnapshot}=await import("../src/metrics-cli.mjs");
  const root=mkdtempSync(join(tmpdir(),"aesel-live-"));
  t.after(()=>rmSync(root,{recursive:true,force:true}));
  const now=Date.now(), id="private-local-id", start={kind:"turn",status:"started",id:"a",ts:now-1000};
  for (const [name,handle,hidden] of [[id,"alice",false],["second","bob",false],["hidden","alice",true]]) {
    mkdirSync(join(root,name));
    writeFileSync(join(root,name,"meta.json"),JSON.stringify({session_id:name,handle,private:hidden,subject:"secret"}));
    writeFileSync(join(root,name,"events.jsonl"),JSON.stringify(start)+"\n");
  }
  const read=()=>dashboardReport(weekSnapshot(now,root,{handleFilter:"alice",threadName:()=>"sokot"}));
  const append=e=>appendFileSync(join(root,id,"events.jsonl"),JSON.stringify(e)+"\n");
  assert.equal(read().threads.length,1);
  assert.equal(read().threads[0].status,"open");
  append({kind:"tool_receipt",turnId:"a",toolId:"t",tool:"bash",origin:"host",ts:now-500});
  append({kind:"response_receipt",turnId:"a",roundId:"r",input:10,output:4,costUSD:.02,ts:now-400});
  assert.equal(read().threads[0].tools,1);
  assert.equal(read().threads[0].tokens,14);
  append({...start,ts:now-100,status:"completed"});
  const report=read();
  assert.equal(report.threads[0].status,"completed");
  assert.equal(report.threads[0].lastAt,now-100);
  assert.equal(report.totals.turns,1);
  assert.match(metricsHTML(report),/sokot/);
  assert.doesNotMatch(JSON.stringify(report),/private-local-id|secret|alice|bob/);
});
