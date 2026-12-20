import assert from "node:assert/strict";
import test from "node:test";
import { TaskHandoff } from "../src/task-handoff.mjs";
import { freshTicketNeeded } from "../src/rax-loop.mjs";
import { sampleRequest, sampleText } from "../src/surface-controls.mjs";
import { sourceCommand } from "../src/source-command.mjs";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const read = value => JSON.parse(value.split("\n").at(-1));

test("a local task record carries only bounded work evidence and explicit next check", () => {
  const checkpoint = new TaskHandoff("/work");
  assert.equal(checkpoint.render(), "");
  checkpoint.begin("Measure frame cadence under the prompt");
  checkpoint.observe({type:"fileChange", changes: [{path:"/work/client.mjs"}, {path:"../external.txt"}]}, "ok");
  checkpoint.observe({type:"commandExecution", command:"TOKEN=secret node --test x", exitCode:2, output:"private result"}, "failed");
  checkpoint.observe({type:"commandExecution", command:"node --test y", exitCode:0}, "ok");
  checkpoint.observe({type:"dynamicToolCall", tool:"ac_source", input:{text:"private literal"}}, "failed");
  checkpoint.finish("Done", "completed");
  checkpoint.begin("and check the focused case");
  checkpoint.finish("Found a regression. ```js\nprivate listing\n```", "completed");
  const text = checkpoint.render({head:"abc123456", next:"Verify the new build", sample:{
    revision:"fffffff", scene:"prompt", focused:true, displayFps:120, drawFps:30, handle:"private account",
  }});
  assert.doesNotMatch(text, /secret|external|private/);
  const data = read(text);
  assert.match(data.goal, /cadence/);
  assert.match(data.latestRequest, /focused/);
  assert.equal(data.localHead,"abc123456");
  assert.deepEqual(data.edited, ["client.mjs"]);
  assert.deepEqual(data.exitedZero, ["test command"]);
  assert.deepEqual(data.failedAttempts, ["test command (exit 2)", "source lookup"]);
  assert.equal(data.lastRaxSample.drawFps,30);
  assert.equal(data.nextCheck, "Verify the new build");
  checkpoint.begin("Create the billing table");
  checkpoint.finish("private partial answer", "interrupted");
  assert.doesNotMatch(checkpoint.render(), /cadence|prompt|client.mjs|private/);
  checkpoint.clear();
  assert.equal(checkpoint.render(), "");
});

test("unusually long replies and quoted tasks remain bounded valid data", () => {
  const checkpoint = new TaskHandoff("/work");
  checkpoint.begin('"'.repeat(4000));
  checkpoint.begin("and " + '"'.repeat(4000));
  checkpoint.finish('"'.repeat(20000), "completed");
  const summary = checkpoint.render({next:"A".repeat(1000)});
  assert.ok(summary.length < 3200);
  assert.match(read(summary).nextCheck, /^A/);
});

test("single-file edits are included and control characters cannot expand the handoff", () => {
  const checkpoint = new TaskHandoff("/work");
  checkpoint.begin("check " + "🌱".repeat(400));
  checkpoint.observe({type:"fileChange",path:"src/frame.mjs"},"ok");
  checkpoint.finish("preview", "completed");
  const summary=checkpoint.render({next:"test "+"\x00".repeat(1500)+" again"});
  assert.deepEqual(read(summary).edited,["src/frame.mjs"]);
  assert.ok(read(summary).goal.isWellFormed());
  assert.equal(read(summary).nextCheck,"test again");
});

test("large ticket contexts stay warm for related requests and mixed batches", () => {
  const previous = [{ticket:"ababab", task:"Measure the wire renderer in the prompt"}];
  const tasks = (...values) => values.map(text => ({text:"Rax ticket ffffff. " + text}));
  const next = tasks("Build a staircase to the roof");
  assert.equal(freshTicketNeeded(60000,next,previous), false);
  assert.equal(freshTicketNeeded(260000,next,previous), true);
  for (const task of ["the renderer speed", "and make it blue", "same as ababab", "faster", "fix wire again"]) {
    assert.equal(freshTicketNeeded(260000,tasks(task),previous), false, task);
    assert.equal(freshTicketNeeded(260000,[...next,...tasks(task)],previous), false, task);
  }
});

test("direct sample commands validate options and distinguish draw from callback rate", () => {
  assert.deepEqual(sampleRequest("prompt-over-rax 3s 1234567 unfocused wait=8"), {surface:"rax",action:"sample",scene:"prompt-over-rax",seconds:3,revision:"1234567",focused:false,waitSeconds:8});
  for (const arg of ["override", "0s", "11s", "wait=31", "focused unfocused", "rax prompt"]) assert.throws(() => sampleRequest(arg));
  assert.equal(sampleText({status:"asking",next:"Approve."}), "Approve.");
  assert.match(sampleText({displayFps:120,drawFps:30,frames:240}), /120 callback fps · 30 draw fps/);
});

test("direct source command continues in the terminal without a model or stale reads", async t => {
  const cwd = mkdtempSync(join(tmpdir(),"aesel-source-"));
  t.after(() => rmSync(cwd,{recursive:true,force:true}));
  const file = join(cwd,"one file.mjs");
  writeFileSync(file,Array.from({length:500},(_,i) => "paint " + (i+1)).join("\n"));
  const {text,next} = await sourceCommand(cwd,'"one file.mjs" #4-200');
  assert.match(text,/4\tpaint 4/);
  assert.match((await sourceCommand(cwd,"more",next)).text,/200\tpaint 200/);
  assert.match((await sourceCommand(cwd,'"one file.mjs" paint 459')).text,/459\tpaint 459/);
  writeFileSync(file,"abc");
  await assert.rejects(() => sourceCommand(cwd,"more",next), /changed/);
  const name='"one file.mjs"';
  writeFileSync(file,["const paint=()=>42; // \x1b[31mcolor\x1b[0m",...Array.from({length:300},(_,i)=>"function show"+i+"(){ paint() }")].join("\n"));
  const symbol=await sourceCommand(cwd,"--symbol "+name+" paint");
  assert.match(symbol.text,/paint=\(\)=>42/);
  assert.doesNotMatch(symbol.text,/\x1b/);
  const refs=await sourceCommand(cwd,"--references "+name+" paint");
  assert.match(refs.text,/301 syntactic occurrences/);
  assert.ok(refs.next);
  assert.match((await sourceCommand(cwd,"more",refs.next)).text,/show2\d\d/);
  const outline=await sourceCommand(cwd,"--outline "+name+" show29");
  assert.match(outline.text,/11 matching symbols/);
  assert.doesNotMatch(outline.text,/show30/);
  await assert.rejects(sourceCommand(cwd,name,null,{signal:AbortSignal.abort()}),{name:"AbortError"});
});
