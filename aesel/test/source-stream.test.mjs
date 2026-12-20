import test from "node:test";
import assert from "node:assert/strict";
import { mkdtempSync, rmSync, writeFileSync, appendFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { streamSource } from "../src/source-stream.mjs";
import { readSourceAsync, handle } from "../src/tools.mjs";
import { runWorkspaceTool } from "../src/workspace-tools.mjs";

function fixture(t, source) {
  const cwd = mkdtempSync(join(tmpdir(), "aesel-stream-"));
  t.after(()=>rmSync(cwd,{recursive:true,force:true}));
  const file = join(cwd,"sample.log");
  writeFileSync(file,source);
  return {cwd,file};
}

test("previews skip oversized tails and a shared batch cursor survives the switch to streaming",async t=>{
  const rows=["🌱".repeat(4_200_000),"second","🌱🌱🌱","fourth"];
  const {file,cwd}=fixture(t,rows.join("\r\n"));
  const expected="1\t🌱🌱🌱…\n2\tsec…\n3\t🌱🌱🌱\n4\tfou…";
  assert.equal((await streamSource(file,{width:3})).text,expected);
  assert.equal((await streamSource(file,{width:3,end:1})).text,expected.split("\n")[0]);
  const page=await streamSource(file,{width:3,limit:1});
  assert.ok(page.next);
  await assert.rejects(streamSource(file,{width:2,cursor:page.next}),/changed/);
  await assert.rejects(streamSource(file,{text:"second",width:2}),/range/);
  writeFileSync(join(cwd,"first"),"z".repeat(5900));
  const args={file:"first",start:1,end:1,also:[{file:"sample.log",start:1,end:4,width:3}]};
  const first=await readSourceAsync(cwd,args);
  assert.ok(first.next);
  const {result}=await handle({id:2,method:"tools/call",params:{name:"ac_source",arguments:{...args,cursor:first.next}}},{cwd});
  assert.ok(result.content[0].text.endsWith(expected));
  appendFileSync(file,"changed");
  await assert.rejects(readSourceAsync(cwd,{...args,cursor:first.next}),/changed/);
});

async function all(file,args,maxChars=127) {
  let cursor;
  const rows=[];
  for (let i=0; i<1000; i++) {
    const page=await streamSource(file,{...args,cursor},{maxChars});
    assert.ok(page.text.length<=maxChars);
    assert.ok(page.text.isWellFormed());
    if (page.text) rows.push(...page.text.split("\n").filter(s=>s!=="…"));
    if (!page.next) return rows;
    assert.notEqual(cursor,page.next);
    cursor=page.next;
  }
  assert.fail("continuation never reached the end");
}

test("sparse reads resume at the right byte across Unicode and CRLF", async t=>{
  const text = "abc🌱".repeat(470);
  const {file}=fixture(t,"first\r\n"+text+"\r\nthree\r\nfour");
  const rows=await all(file,{start:2,end:3},68);
  assert.equal(rows.pop(),"3\tthree");
  assert.equal(rows.map(row=>row.slice(row.indexOf("\t")+1)).join(""),text);
  assert.deepEqual(await all(file,{start:3,end:4,limit:1}),["3\tthree","4\tfour"]);
});

test("literal windows merge without loss when context spans pages and match limits", async t=>{
  const lines=Array.from({length:157},(_,i)=>i%11===0 || i%8===2 ? "hit-"+i : "other-"+i);
  const {file}=fixture(t,lines.join("\n")+"\n");
  for (const context of [0,1,4,12]) for(const limit of [1,2,6]) {
    const expected=lines.flatMap((line,i)=>lines.slice(Math.max(0,i-context),i+context+1).some(x=>x.includes("hit")) ? [(i+1)+"\t"+line] : []);
    assert.deepEqual(await all(file,{text:"hit",context,limit}),expected);
  }
});

test("a match straddling two chunks and an oversized line both remain reachable", async t=>{
  const chunk=256*1024;
  const {file,cwd}=fixture(t,"x".repeat(chunk-3)+"need🌱le\nlast\n"+"y".repeat(8*1024*1024));
  const args={file:"sample.log", text:"need🌱le", context:0};
  const result=await handle({method:"tools/call",id:2,params:{name:"ac_source",arguments:args}},{cwd});
  assert.match(result.result.content[0].text,/^rev [0-9a-f]{16}\n1@\d+\tneed🌱le$/);
  const hosted=await runWorkspaceTool("read_file",{path:file,offset:2,limit:1},{cwd});
  assert.match(hosted,/^2\tlast\nrev /);
  const a=await readSourceAsync(cwd,{file,start:3});
  assert.ok(a.next);
  const b=await readSourceAsync(cwd,{file,start:3,cursor:a.next});
  assert.notEqual(a.next,b.next);
  assert.ok(b.text.startsWith("3@"));
  appendFileSync(file,"changed");
  await assert.rejects(readSourceAsync(cwd,{file,start:3,cursor:b.next}), /changed/);
  const controller=new AbortController();
  const pending=streamSource(file,{text:"not present"},{signal:controller.signal});
  controller.abort();
  await assert.rejects(pending,{name:"AbortError"});
});

test("giant context lines are clipped after checking for hits in their tails", async t=>{
  const giant="🌱".repeat(160000);
  const {file}=fixture(t,giant+"\nneedle a\n"+giant+"needle b\n"+giant);
  const rows=await all(file,{text:"needle",context:1,limit:1},95);
  assert.deepEqual(rows,["1\t"+"🌱".repeat(31)+"…","2\tneedle a","3@640000\tneedle b","4\t"+"🌱".repeat(31)+"…"]);
});

test("sparse chunk summaries preserve line numbers, cross-chunk context and edits",async t=>{
  // Exactly 8192 rows per chunk. Include matches both near and far from a boundary.
  const lines=Array.from({length:41000},(_,i)=>String(i+1).padStart(31,"x"));
  const hits=[8193,24710,40962];
  for (const n of hits) lines[n-1]=lines[n-1].replace("xxxx","find");
  const {file}=fixture(t,lines.join("\n"));
  const around=(n,context)=>lines.slice(n-context-1,n+context).map((row,i)=>(n-context+i)+"\t"+row);
  const range={start:40961,end:40963};
  assert.equal((await streamSource(file,{text:"absent"})).text,"");
  assert.deepEqual(await all(file,range),around(40962,1));
  for (const context of [0,1,12]) {
    const results=await all(file,{text:"find",context,limit:1},173);
    assert.deepEqual(results,hits.flatMap(n=>around(n,context)));
  }
  assert.deepEqual(await all(file,{text:"find",start:8191,end:8194,context:12}),around(8193,2).slice(0,4));
  lines[0]="empty\nextra";
  writeFileSync(file,lines.join("\n"));
  assert.equal((await streamSource(file,{start:40963,end:40963})).text,"40963\t"+lines[40961]);
});
