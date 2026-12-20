import test from "node:test";
import assert from "node:assert/strict";
import { mkdtempSync, mkdirSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { aggregate } from "../src/metrics-cli.mjs";
import { lookupFile } from "../src/workspace-tools.mjs";

function temporary(t) {
  const dir=mkdtempSync(join(tmpdir(),"aesel-metrics-"));
  t.after(()=>rmSync(dir,{recursive:true,force:true}));
  return dir;
}

test("aggregate deduplicates receipts and pairs legacy calls without exporting content", t=>{
  const root=temporary(t);
  function session(name,isPrivate,events){
    const dir=join(root,name);mkdirSync(dir);
    writeFileSync(join(dir,"meta.json"),JSON.stringify({session_id:name,private:isPrivate,engine:"ac",subject:"sensitive-subject"}));
    writeFileSync(join(dir,"events.jsonl"),events.map((e,i)=>JSON.stringify({ts:i+1,...e})).join("\n"));
  }
  const start={kind:"turn",status:"started",id:"1",version:"0.8.67"};
  const round={kind:"response_receipt",turnId:"1",roundId:"x",input:5,output:2,costUSD:.01,complete:true};
  const tool={kind:"tool_receipt",turnId:"1",roundId:"x",toolId:"a",tool:"bash",origin:"host",elapsedMs:3,resultBytes:4,outcome:"failed",repeated:true};
  session("a",false,[{kind:"user",text:"sensitive-prompt"},start,
    {kind:"tool_call",id:"tool-a",name:"command",input:"cd /private; rg sensitive-text"},
    tool,tool,round,round,{kind:"tool_result",id:"tool-a"},{kind:"turn",status:"completed",id:"1",tokens:7,costUSD:.01},
    start,{kind:"tool_call",id:"lost",name:"command",input:"sensitive-program"},{kind:"turn",status:"failed",id:"1"}]);
  session("b",true,[start,{kind:"turn",id:"1",status:"completed",tokens:2,costUSD:0}]);
  const result=aggregate({root});
  assert.equal(result.totals.turns,2);
  assert.equal(result.totals.turnsWithUSD,1);
  assert.equal(result.totals.reportedUSD,.01);
  assert.equal(result.totals.tokens,7);
  assert.equal(result.coverage.privateSkipped,1);
  assert.equal(result.coverage.detailedToolCalls,1);
  assert.equal(result.coverage.legacyToolCalls,1);
  assert.equal(result.leadingCommands.rg,1);
  const bash=result.byTool.find(r=>r.tool==="bash");
  assert.deepEqual([bash.failed,bash.repeats,bash.duration.p95Ms],[1,1,3]);
  assert.equal(result.responseToolMix["host/bash"].reportedUSD,.01);
  assert.equal(aggregate({root,includePrivate:true}).totals.turnsWithUSD,2);
  assert.equal(aggregate({root,until:2}).totals.turns,0);
  assert.equal(aggregate({root,versionFilter:"different"}).totals.turns,0);
  assert.doesNotMatch(JSON.stringify(result),/sensitive|\/private/);
});

test("one-file lookup returns bounded literal matches and merges overlapping context", async t=>{
  const dir=temporary(t), file=join(dir,"source with spaces.txt");
  writeFileSync(file,"one\r\n[a]\r\nthree\r\n[a]\r\nfive\r\nsix\r\n[a]");
  assert.equal(await lookupFile(file,"[a]",{context:1,limit:2}),"1\tone\n2\t[a]\n3\tthree\n4\t[a]\n5\tfive");
  assert.equal(await lookupFile(file,"[a]",{context:0,limit:2}),"2\t[a]\n…\n4\t[a]");
  assert.equal(await lookupFile(file,"absent"),"No matches.");
  await assert.rejects(lookupFile(file,""),/literal/);
  await assert.rejects(lookupFile(file,"a",{context:-1}),/context/);
  await assert.rejects(lookupFile(join(dir,"missing"),"a"),/ENOENT/);
});

test("weekly snapshots enforce a seven-day window, exclude private data and escape imported labels", async t=>{
  const {weekSnapshot}=await import("../src/metrics-cli.mjs");
  const {metricsHTML}=await import("../src/metrics-view.mjs");
  const root=temporary(t), until=Date.UTC(2026,10,30), from=until-7*86400000;
  for (const [id,ts,privateSession] of [["included",from,false],["old",from-1,false],["future",until,false],["private",from,true]]) {
    const dir=join(root,id);mkdirSync(dir);
    writeFileSync(join(dir,"meta.json"),JSON.stringify({session_id:id,private:privateSession}));
    writeFileSync(join(dir,"events.jsonl"),JSON.stringify({kind:"turn",id:"turn",status:"started",ts}));
  }
  const report=weekSnapshot(until,root);
  assert.equal(report.totals.turns,1);
  assert.equal(report.coverage.privateSkipped,1);
  assert.equal(Date.parse(report.window.from),from);
  report.leadingCommands={"<unsafe>":1};
  const html=metricsHTML(report);
  assert.match(html,/&lt;unsafe&gt;/);
  assert.doesNotMatch(html,/<unsafe>|\$0\.00000/);
  assert.throws(()=>weekSnapshot(until,join(root,"missing")));
});

test("archive survives invalid, stale and out-of-order collections and keeps a daily snapshot", async t=>{
  const {archive}=await import("../scripts/archive-metrics.mjs");
  const {weekSnapshot}=await import("../src/metrics-cli.mjs");
  const {readFileSync,readdirSync}=await import("node:fs");
  const root=temporary(t), dir=join(root,"archive"), now=Date.UTC(2026,11,2,14);
  const raw=JSON.stringify(weekSnapshot(now,root));
  archive(raw,dir,now);
  archive(raw,dir,now);
  assert.deepEqual(readdirSync(dir).sort(),["2026-12-02.json","latest.json"]);
  assert.throws(()=>archive("{}",dir,now));
  assert.throws(()=>archive(raw,dir,now+86400000));
  assert.throws(()=>archive(JSON.stringify(weekSnapshot(now-100,root)),dir,now),/backwards/);
  assert.equal(readFileSync(join(dir,"latest.json"),"utf8"),raw);
});

test("late Codex receipts and replayed provider response IDs count once", t=>{
  const root=temporary(t), dir=join(root,'session');mkdirSync(dir);
  writeFileSync(join(dir,'meta.json'),JSON.stringify({session_id:'session',engine:'codex'}));
  const round={kind:'response_receipt',provider:'codex',turnId:'first',roundId:'one',providerResponseId:'a',totalTokens:100,complete:true,cacheRead:60};
  writeFileSync(join(dir,'events.jsonl'),[
    {kind:'turn',status:'started',id:'first'},round,{...round,roundId:'alternate-local-id'},
    {kind:'turn',status:'completed',id:'first',tokens:100},
    {kind:'turn',status:'started',id:'next'},
    {...round,roundId:'two',providerResponseId:'b',totalTokens:70,cacheRead:55},
    {...round,turnId:'next'},
  ].map((e,i)=>JSON.stringify({ts:i+1,...e})).join('\n'));
  const report=aggregate({root});
  assert.equal(report.totals.tokens,170);
  assert.equal(report.coverage.responses,2);
  assert.equal(report.coverage.cacheReadTokens,115);
});

test("Claude history uses process deltas before filters and respects explicit turn scope",t=>{
  const root=temporary(t), dir=join(root,"cli");mkdirSync(dir);
  writeFileSync(join(dir,"meta.json"),JSON.stringify({session_id:"cli",engine:"claude"}));
  const events=[];
  function turn(index,costUSD,scope,threadId="thread"){
    const id="turn-"+index;
    events.push({kind:"turn",id,status:"started"},
      {kind:"response_receipt",turnId:id,threadId,provider:"anthropic",roundId:"r"+events.length,
        input:2,cacheRead:10,cacheWrite:4,output:5,reasoningTokens:2,totalTokens:21,complete:true},
      {kind:"turn",id,status:"completed",costUSD,costScope:scope,tokens:scope?21:21*index});
  }
  turn(1,4);turn(2,6);turn(3,7);
  events.push({kind:"engine",status:"restarted",engine:"claude"});
  turn(1,1);turn(2,1.25);turn(3,2,"turn");turn(4,3,"turn");
  turn(9,900,undefined,"unknown-baseline");
  writeFileSync(join(dir,"events.jsonl"),events.map((e,i)=>JSON.stringify({ts:i+1,...e})).join("\n"));
  const r=aggregate({root});
  assert.equal(r.totals.reportedUSD,13.25);
  assert.equal(r.totals.turnsWithUSD,7);
  assert.equal(r.coverage.claudeTurnsAdjusted,5);
  assert.equal(r.coverage.claudeTurnsUnpriced,1);
  assert.equal(r.totals.tokens,8*21);
  assert.equal(r.byEngine.claude.reasoningTokens,16);
  assert.equal(r.byEngine.claude.lastInput,16);
  assert.equal(aggregate({root,since:4,until:7}).totals.reportedUSD,2);
  const partial=aggregate({root,until:6});
  assert.equal(partial.totals.open,1);
  assert.equal(partial.totals.reportedUSD,4);
  assert.equal(partial.totals.tokens,42);
});

test("a restored Claude thread keeps its previous watermark across launches and time filters",t=>{
  const root=temporary(t);
  for(const [name,ts,cost,extra] of [
    ["a",1,4,{}], ["b",5,5.5,{}], ["c",9,null,{costScope:"turn",counterScope:"unknown",counterUSD:7}],
    ["d",13,.25,{costScope:"turn",counterScope:"continued",counterUSD:7.25}],
  ]) {
    const dir=join(root,name);mkdirSync(dir);
    writeFileSync(join(dir,"meta.json"),JSON.stringify({session_id:name,engine:"claude",started:new Date(ts).toISOString()}));
    writeFileSync(join(dir,"events.jsonl"),[
      {ts,kind:"turn",status:"started",id:"turn-1"},
      {ts:ts+1,kind:"response_receipt",turnId:"turn-1",provider:"anthropic",threadId:"s",roundId:name,
        input:1,output:10,reasoningTokens:3,totalTokens:11,complete:true},
      {ts:ts+2,kind:"turn",status:"completed",id:"turn-1",costUSD:cost,reasoningTokens:7,...extra},
    ].map(row=>JSON.stringify(row)).join("\n"));
  }
  const report=aggregate({root,since:5});
  assert.equal(report.totals.reportedUSD,1.75);
  assert.equal(report.totals.turnsWithUSD,2);
  assert.equal(report.totals.tokens,33);
  assert.equal(report.totals.reasoningTokens,21);
  assert.equal(report.coverage.unpricedResumes,1);
  assert.equal(aggregate({root,since:5,until:9}).totals.reportedUSD,1.5);
});
