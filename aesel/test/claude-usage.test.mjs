import test from "node:test";
import assert from "node:assert/strict";
import {ClaudeUsage, usageBaseline, usageCounts, sumUsage, inputSize} from "../src/libaesel.mjs";
import {mkdtempSync,readdirSync,readFileSync,rmSync,statSync,writeFileSync} from "node:fs";
import {join} from "node:path";
import {tmpdir} from "node:os";
import {beginTurnActivity, recordTurnUsage, finishTurnActivity} from "../src/turn-activity.mjs";

const model = "claude-fable-5-2";
const raw = (inputTokens, cacheReadInputTokens, cacheCreationInputTokens, outputTokens, costUSD) =>
  ({inputTokens, cacheReadInputTokens, cacheCreationInputTokens, outputTokens, costUSD});
const result = (usage, other={}) => ({modelUsage:{[model]:usage}, total_cost_usd:usage.costUSD, ...other});

test("session baselines isolate accounts and persist only model counters",t=>{
  const dir=mkdtempSync(join(tmpdir(),"aesel-usage-")),root=join(dir,"cache");
  t.after(()=>rmSync(dir,{recursive:true,force:true}));
  const cache=usageBaseline({root,owner:"owner-one"});
  const threadId="private-thread";
  const entry={threadId,costUSD:2,models:{[model+"[1m]"]:{...raw(10,10,10,5,2),request:"private prompt"}}};
  cache.save(entry);
  cache.save(entry);
  assert.equal(readdirSync(root).length,1);
  const file=join(root,readdirSync(root)[0]);
  assert.doesNotMatch(readFileSync(file,"utf8"),/private|owner|prompt/);
  if (process.platform!=="win32") {
    assert.equal(statSync(file).mode & 0o777,0o600);
    assert.equal(statSync(root).mode & 0o777,0o700);
  }
  assert.equal(cache.read(threadId).models[model+"[1m]"].totalTokens,35);
  assert.equal(usageBaseline({root,owner:"owner-two"}).read(threadId),null);
  writeFileSync(file,"{");
  assert.equal(cache.read(threadId),null);
});

test("fresh, read and written counts are disjoint and thinking is part of output", () => {
  const c=usageCounts({input_tokens:5, cache_read_input_tokens:80, cache_creation_input_tokens:15,
    output_tokens:20, output_tokens_details:{thinking_tokens:7}});
  assert.equal(c.totalTokens,120);
  assert.equal(c.reasoningTokens,7);
  assert.equal(inputSize(c),100);
  const other=usageCounts({prompt_tokens:100,prompt_tokens_details:{cached_tokens:80,cache_write_tokens:15},
    completion_tokens:20, completion_tokens_details:{reasoning_tokens:7}});
  assert.deepEqual(other,c);
  assert.equal(sumUsage([c,{...other,costUSD:.3}]).costUSD,null);
  assert.equal(sumUsage([c,other]).totalTokens,240);
});

test("deduplicate stream copies, subtract only the running readings and include auxiliary usage", () => {
  const meter=new ClaudeUsage(), state={};
  function apply(turn) {
    beginTurnActivity(state, meter.turnId, "thread", 0);
    const events=meter.finish(turn,model);
    for (const {usage,lastInput} of events.usage) recordTurnUsage(state,usage,lastInput);
    return events;
  }
  meter.start("thread","one");
  meter.observe("id",model,{input_tokens:2, cache_read_input_tokens:200, cache_creation_input_tokens:70});
  meter.observe("id",null,{output_tokens:20,output_tokens_details:{thinking_tokens:9}});
  assert.equal(meter.checkpoint("id",model).totalTokens,292);
  meter.observe("id",model,{input_tokens:2,output_tokens:19});
  assert.equal(meter.checkpoint("id",model),undefined);
  const a=apply(result(raw(2,200,70,20,4)));
  assert.equal(a.receipts.length,0);
  assert.equal(a.costUSD,4);
  assert.equal(state.spend.tokens,292);
  assert.match(finishTurnActivity(state,"completed",1200).text,/292 tokens · 9 reasoning tokens · 2 fresh · 200 cached · 70 written · 20 out · 272 last input/);
  meter.start("thread","two");
  meter.observe("two",model,raw(1,150,30,15));
  meter.observe("three",model,raw(2,170,50,25));
  const b=apply(result(raw(8,620,150,66,5.25)));
  assert.equal(b.costUSD,1.25);
  assert.equal(b.receipts.length,3);
  const aux=b.receipts.at(-1);
  assert.deepEqual([aux.scope,aux.input,aux.cacheRead,aux.output,aux.totalTokens],["turn-remainder",3,100,6,109]);
  assert.equal(b.lastInput,222);
  assert.equal(state.turnActivity.lastInput,222);
  assert.equal(state.turnActivity.tokens,552);
  assert.equal(state.spend.usd,5.25);
  assert.equal(state.spend.tokens,844);
  assert.equal(sumUsage(b.receipts).totalTokens,552);
});

test("fallback models are metered independently, including the last input and model-only results", () => {
  const meter=new ClaudeUsage();
  meter.start("t","first");
  meter.finish(result(raw(10,20,30,40,1)),model);
  meter.start("t","second");
  meter.observe("next","alternate", raw(10,50,10,5));
  const second=meter.finish({modelUsage:{[model]:raw(10,20,30,40,1),alternate:raw(10,50,10,5,.125)}},model);
  assert.deepEqual(second.usage.map(x=>x.model),["alternate"]);
  assert.equal(second.costUSD,.125);
  assert.equal(second.lastInput,70);
  assert.equal(second.receipts.length,1);
  meter.start("t","third");
  const final=meter.finish({modelUsage:{[model]:raw(30,21,35,55,2),alternate:raw(10,50,10,5,.125)}},model);
  assert.equal(final.costUSD,1);
  assert.deepEqual(final.receipts.map(x=>[x.scope,x.totalTokens]),[["turn-model",41]]);
  assert.equal(final.lastInput,null);
});

test("missing readings, interruptions and counter resets do not import prior costs", () => {
  const meter=new ClaudeUsage();
  meter.start("t","first");
  meter.observe("one",model,raw(3,5,1,0));
  const a=meter.finish({terminal_reason:"aborted_streaming",total_cost_usd:4},model);
  assert.equal(a.receipts[0].complete,false);
  assert.equal(a.lastInput,null);
  assert.equal(a.costUSD,4);
  meter.start("t","second");
  const b=meter.finish({usage:{input_tokens:10,output_tokens:2}},model);
  assert.equal(b.costUSD,null);
  assert.equal(b.receipts[0].totalTokens,12);
  meter.start("t","third");
  meter.observe("three",model,raw(2,0,0,1));
  const c=meter.finish({total_cost_usd:7},model);
  assert.equal(c.costUSD,null);
  assert.equal(c.receipts[0].totalTokens,3);
  meter.start("t","fourth");
  assert.equal(meter.finish({total_cost_usd:2},model).costUSD,null);
  meter.start("t","fifth");
  assert.equal(meter.finish({total_cost_usd:2},model).costUSD,0);
});

test("thinking reported at turn scope does not create another response or add to output",()=>{
  const meter=new ClaudeUsage();
  meter.start("s","one");
  meter.observe("a",model,raw(2,20,8,12));
  meter.checkpoint("a",model);
  const answer=meter.finish(result(raw(2,20,8,12,1),{usage:{output_tokens:12,output_tokens_details:{thinking_tokens:9}}}),model);
  assert.equal(answer.reasoningTokens,9);
  assert.equal(answer.usage[0].usage.reasoningOutputTokens,9);
  assert.equal(answer.usage[0].usage.outputTokens,12);
  assert.equal(answer.receipts.length,0);
  meter.start("s","two");
  meter.observe("b",model,raw(2,20,8,12));
  meter.checkpoint("b",model);
  meter.observe("c",model,raw(2,30,8,0));
  const stopped=meter.finish({terminal_reason:"aborted_streaming"},model);
  assert.equal(stopped.lastInput,30);
  assert.equal(stopped.receipts[0].complete,false);
});

test("resume verifies a matching session baseline and detects reset, missing and stale readings", () => {
  const first=new ClaudeUsage();
  first.start("prior","one");
  first.finish(result(raw(10,100,25,40,3)),model);
  const baseline=first.baseline();
  const usage=raw(2,20,5,8);
  const next=(prior,summary,thread="prior")=>{
    const meter=new ClaudeUsage({resumeThreadId:thread, baseline:prior});
    meter.start(thread,"two");
    meter.observe("two",model,usage);
    const got=meter.finish(result(summary,{usage}),model);
    assert.equal(got.lastInput,27);
    assert.equal(sumUsage(got.receipts).totalTokens,35);
    assert.equal(sumUsage(got.usage.map(e=>e.usage)).totalTokens,35);
    return got;
  };
  for (const prior of [undefined, {...baseline,threadId:"other"}, {...baseline,models:{[model]:raw(3,30,8,17,1)}}]) {
    const got=next(prior, raw(12,120,30,48,3.5));
    assert.equal(got.scope,"unknown");
    assert.equal(got.costUSD,null);
  }
  const saved=next(baseline,raw(12,120,30,48,3.5));
  assert.equal(saved.costUSD,.5);
  assert.equal(saved.scope,"continued");
  const reset=next(baseline,{...usage,costUSD:.5});
  assert.equal(reset.scope,"reset");
  assert.equal(reset.costUSD,.5);
});

test("the CLI canonical model and long-context suffix describe the same response", () => {
  for (const name of [model+"[1m]", "alias"]) {
    const meter=new ClaudeUsage();
    meter.start("t","1");
    meter.observe("first",model,raw(2,600,50,45));
    const got=meter.finish({modelUsage:{[name]:{...raw(2,600,50,45,4), ...(name==="alias"?{canonicalModel:model}:{})}}},model);
    assert.equal(got.usage.length,1);
    assert.equal(got.receipts.length,1);
    assert.equal(got.costUSD,4);
  }
  assert.equal(usageCounts({outputTokens:9,thinkingTokens:6}).reasoningTokens,6);
  assert.equal(sumUsage([{inputTokens:8,outputTokens:9},{totalTokens:100}]).totalTokens,117);
});

test("a model omitted during fallback keeps its counters through canonical name changes",()=>{
  const meter=new ClaudeUsage();
  meter.start("s","a");
  meter.finish({modelUsage:{alias:{...raw(10,100,40,15,1),canonicalModel:model}}},model);
  meter.start("s","b");
  const b=meter.finish({modelUsage:{alternate:raw(2,50,2,8,.2)}},model);
  assert.equal(b.costUSD,.2);
  meter.start("s","c");
  meter.observe("c",model,raw(1,40,3,5));
  const c=meter.finish({modelUsage:{[model+"[1m]"]:raw(11,140,43,20,1.25)}},model);
  assert.equal(sumUsage(c.receipts).totalTokens,49);
  assert.equal(c.costUSD,.25);
  assert.equal(c.receipts.length,1);
});

test("turn-only auxiliary counters are reconciled once even with a model table",()=>{
  const meter=new ClaudeUsage();
  meter.start("s","a");
  meter.observe("response",model,raw(3,50,5,4));
  const turn=meter.finish(result(raw(3,50,5,4,.5),{usage:raw(6,90,8,10)}),model);
  assert.equal(turn.receipts[1].scope,"turn-remainder");
  assert.equal(sumUsage(turn.receipts).totalTokens,114);
  assert.equal(sumUsage(turn.usage.map(x=>x.usage)).totalTokens,114);
  assert.equal(turn.lastInput,58);
  assert.equal(turn.costUSD,.5);
});

test("a new fallback on resume cannot import a previous model's lifetime cost",()=>{
  const first=new ClaudeUsage();
  first.start("s","one");
  first.finish(result(raw(1,5,4,8,3)),model);
  const usage=raw(2,10,8,3);
  for (const [reported,cost,expected] of [[3.5,.5,.5],[.5,.5,.5],[3.5,undefined,null]]) {
    const meter=new ClaudeUsage({resumeThreadId:"s",baseline:first.baseline()});
    meter.start("s","two");
    meter.observe("second","alternate",usage);
    const t=meter.finish({usage,modelUsage:{alternate:{...usage,costUSD:cost}},total_cost_usd:reported},model);
    assert.equal(t.costUSD,expected);
    assert.equal(sumUsage(t.receipts).totalTokens,23);
  }
});

test("a missing model table falls back to a turn report without counting the gap later", () => {
  const meter=new ClaudeUsage();
  for (let i=1;i<=4;i++) {
    const usage=raw(3,10,20,5);
    meter.start("t","turn-"+i);
    meter.observe("one"+i,model,{inputTokens:3,outputTokens:5});
    const message=i===2 ? {usage} : result(raw(i*3,i*10,i*20,i*5,i),{usage});
    const turn=meter.finish(message,model);
    assert.equal(sumUsage(turn.receipts).totalTokens,38);
  }
});
