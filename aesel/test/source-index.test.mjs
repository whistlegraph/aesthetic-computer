import test from "node:test";
import assert from "node:assert/strict";
import {mkdtempSync, writeFileSync, symlinkSync, renameSync, rmSync, utimesSync, statSync} from "node:fs";
import {tmpdir} from "node:os";
import {join} from "node:path";
import {createSourceCache, indexSource, sourcePage, readSource, readSourceAsync, sourceCommand, outlineText, symbolText} from "../src/libaesel.mjs";
import {examples, handle, referencesText} from "../src/tools.mjs";
import {runWorkspaceTool, lookupFile} from "../src/workspace-tools.mjs";

function fixture(t) {
  const dir=mkdtempSync(join(tmpdir(),"aesel-index-"));
  t.after(()=>rmSync(dir,{recursive:true,force:true}));
  return dir;
}

test("previews clip by code point, preserve ordinary reads and bind the width to each cursor",async t=>{
  const cwd=fixture(t), file="sample file.txt";
  const rows=["a🌱cdef","🌱🌱","🌱🌱🌱","tail"];
  writeFileSync(join(cwd,file),rows.join("\r\n"));
  const first=readSource(cwd,{file,width:2,limit:2});
  assert.equal(first.text,"1\ta🌱…\n2\t🌱🌱");
  assert.equal(readSource(cwd,{file,width:2,cursor:first.next}).text,"3\t🌱🌱…\n4\tta…");
  assert.throws(()=>readSource(cwd,{file,width:3,cursor:first.next}),/changed/);
  assert.throws(()=>readSource(cwd,{file,text:"def",width:2}),/range/);
  for (const width of [0,-3,"6",2001,1.5,null]) assert.throws(()=>readSource(cwd,{file,width}),/width/);
  assert.equal(readSource(cwd,{file,end:1}).text,"1\ta🌱cdef");
  const result=await sourceCommand(cwd,'--width 2 "sample file.txt" #1-2,4');
  assert.match(result.text,/1\ta🌱…\n2\t🌱🌱/);
  assert.doesNotMatch(result.text,/3\t/);
  assert.match(result.text,/4\tta…$/);
  const hosted=await runWorkspaceTool("read_file",{path:file,offset:1,limit:1,width:2,also:[{start:3,end:3}]},{cwd});
  assert.match(hosted,/1\ta🌱…/);
  assert.match(hosted,/3\t🌱🌱…/);
});

test("a batch resolves every file, merges adjacent spans, and checks even files on previous pages",async t=>{
  const cwd=fixture(t), other=fixture(t);
  writeFileSync(join(cwd,"one"),"one two three\nsecond\nthird\nfourth\nfifth");
  writeFileSync(join(cwd,"two"),Array.from({length:230},(_,i)=>String(i+1)+"x".repeat(100)).join("\n"));
  writeFileSync(join(other,"private"),"outside");
  symlinkSync(join(other,"private"),join(cwd,"link"));
  const args={file:"one",start:1,end:2,width:3,also:[
    {start:2,end:3},{start:4,end:4},{file:"two",start:1,end:230,width:50},
  ]};
  const first=readSource(cwd,args);
  assert.deepEqual(first,await readSourceAsync(cwd,args));
  assert.match(first.text,/^one 1–4\n1\tone…\n2\tsec…\n3\tthi…\n4\tfou…\ntwo 1–230\n1\t1x{49}…/);
  const pages=[first];
  while (pages.at(-1).next) {
    const page=await readSourceAsync(cwd,{...args,cursor:pages.at(-1).next});
    assert.ok(page.text.length<=6000 && pages.length<10);
    pages.push(page);
  }
  const rows=pages.flatMap(p=>p.text.split("\n").filter(line=>/^\d+\t/.test(line)));
  assert.equal(rows.length,234);
  for (let i=1;i<=230;i++) assert.ok(rows[i+3].startsWith(i+"\t"+i+"x"));
  const cursor=first.next;
  assert.throws(()=>readSource(cwd,{...args,start:2,cursor}),/changed/);
  for (const also of [[],null,[null],[{start:2}],[{file:"link",start:1,end:1}],Array(4).fill({start:1,end:2})]) {
    assert.throws(()=>readSource(cwd,{...args,also}));
  }
  await assert.rejects(readSourceAsync(cwd,args,{signal:AbortSignal.abort()}),{name:"AbortError"});
  writeFileSync(join(cwd,"one"),"replacement");
  assert.throws(()=>readSource(cwd,{...args,cursor}),/changed/);
});

test("plain batched reads continue a giant line without clipping or mixing file contents",async t=>{
  const cwd=fixture(t), file="a";
  writeFileSync(join(cwd,file),"🌱".repeat(8000));
  writeFileSync(join(cwd,"b"),"second");
  const args={file,start:1,end:1,also:[{file:"b",start:1,end:1}]};
  const context={cwd}, pieces=[];
  let cursor;
  do {
    const {result}=await handle({id:1,method:"tools/call",params:{name:"ac_source",arguments:{...args,cursor}}},context);
    const text=result.content[0].text;
    assert.ok(text.isWellFormed() && text.length<=6200);
    pieces.push(text);
    cursor=text.split("cursor ")[1];
    assert.ok(pieces.length<10);
  } while (cursor);
  assert.equal(pieces.join("").match(/🌱/gu).length,8000);
  assert.match(pieces.at(-1),/b 1–1\n1\tsecond$/);
});

function eachPage(doc, args, maxChars=95) {
  const pages=[];
  let cursor;
  do {
    const page=sourcePage(doc,{...args,cursor},{maxChars});
    assert.ok(page.text.length<=maxChars);
    assert.notEqual(page.next, cursor || "no-cursor");
    pages.push(page.text);
    cursor=page.next;
    assert.ok(pages.length<500);
  } while (cursor);
  return pages;
}

test("literal hits merge across page boundaries without repeating surrounding lines",()=>{
  const lines=Array.from({length:270},(_,i)=>i%7===3 || i%9===0 ? i+" (hit)" : "line "+i);
  const doc=indexSource(lines.join("\r\n")+"\r\n");
  for(const context of [0,1,2,4,12]){
    const expected=lines.map((line,i)=>lines.slice(Math.max(0,i-context),i+context+1).some(x=>x.includes("(hit)"))?(i+1)+"\t"+line:null).filter(Boolean);
    for (const limit of [1,3,32]) {
      const got=eachPage(doc,{text:"(hit)",context,limit}).flatMap(t=>t.split("\n")).filter(s=>s!=="…");
      assert.deepEqual(got,expected);
    }
  }
});

test("long single lines resume at an exact column without splitting Unicode",()=>{
  const long="🌟".repeat(500)+"find-me"+"ab".repeat(100);
  const doc=indexSource("first\n"+long+"\nthird");
  const pages=eachPage(doc,{start:2,end:2},72);
  assert.ok(pages.length>10);
  assert.ok(pages.every(s=>s.isWellFormed()));
  assert.equal(pages.map(s=>s.slice(s.indexOf("\t")+1)).join(""),long);
  const search=sourcePage(doc,{text:"find-me",context:0},{maxChars:96});
  assert.match(search.text,/find-me/);
  assert.throws(()=>sourcePage(doc,{text:"other",cursor:search.next}),/changed/);
  assert.throws(()=>sourcePage(doc,{cursor:"bogus"}),/changed/);
});

test("page and content caches are bounded, reused on hits, and invalidated by writes and renames", t=>{
  const cwd=fixture(t), path=join(cwd,"source.js"), other=join(cwd,"other");
  writeFileSync(path,"old\nsecond");
  writeFileSync(other,"new\nsecond");
  const cache=createSourceCache({maxFiles:1});
  const doc=cache.read(path);
  const first=sourcePage(doc,{limit:1});
  assert.equal(doc,cache.read(path));
  assert.equal(sourcePage(doc,{limit:1}),first);
  assert.equal(readSource(cwd,{file:"source.js",limit:1,cursor:first.next}).text,"2\tsecond");
  const {mtime}=statSync(path);
  writeFileSync(path,"NEW\nsecond");utimesSync(path,mtime,mtime);
  assert.notEqual(cache.read(path),doc);
  assert.throws(()=>readSource(cwd,{file:"source.js",cursor:first.next}),/changed/);
  const later=cache.read(path);
  renameSync(other,path);
  assert.notEqual(cache.read(path),later);
  assert.equal(readSource(cwd,{file:"source.js"}).text,"1\tnew\n2\tsecond");
  writeFileSync(other,"s");
  cache.read(other);
  assert.equal(cache.size,1);
  cache.clear();
  assert.equal(cache.bytes,0);
  const tiny=createSourceCache({maxBytes:1});
  tiny.read(path);
  assert.equal(tiny.size,0);
});

test("one native tool serves workspace files, never a symlink escaping the workspace",t=>{
  const cwd=fixture(t), other=fixture(t);
  const call=args=>handle({jsonrpc:"2.0",id:1,method:"tools/call",params:{name:"ac_source",arguments:args}},{cwd}).result;
  const file="target.txt";
  writeFileSync(join(cwd,file),"first\nsecond\nthird");
  const text=call({file,start:1,end:2,limit:1}).content[0].text;
  assert.match(text,/^rev [0-9a-f]+\n1\tfirst\n/);
  const cursor=text.split("cursor ")[1];
  assert.match(call({file,start:1,end:2,limit:1,cursor}).content[0].text,/2\tsecond$/);
  writeFileSync(join(other,file),"outside");
  symlinkSync(join(other,file),join(cwd,"shortcut"));
  assert.equal(call({file:"shortcut"}).isError,true);
  assert.equal(call({file:join(other,file)}).isError,true);
  assert.equal(call({file,text:""}).isError,true);
  assert.match(call({file:"lib/graph.mjs",text:"function",limit:1}).content[0].text,/function/);
});

test("declarations nested in long functions are addressable and ambiguous names get spans",t=>{
  const cwd=fixture(t), file="draw.mjs";
  writeFileSync(join(cwd,file),[
    "export function frame(){","  function drawPanel(){","    return 'visible';","  }",
    "  const setup = () => 0;","  function duplicate() {}","}","function second(){function duplicate() {}}",
  ].join("\n"));
  assert.match(outlineText(cwd,file,{filter:"panel"}),/drawPanel/);
  assert.match(symbolText(cwd,file,"drawPanel"),/visible/);
  assert.match(symbolText(cwd,file,"setup"),/=> 0/);
  assert.match(symbolText(cwd,file,"duplicate"),/6–6, 8–8/);
  const first=symbolText(cwd,file,"frame",{maxLines:2});
  const next=first.split("cursor ")[1];
  assert.match(symbolText(cwd,file,"frame",{maxLines:2,cursor:next}),/3\t +return/);
  writeFileSync(join(cwd,file),"export function frame() {return 'different';}");
  assert.throws(()=>symbolText(cwd,file,"frame",{cursor:next}),/changed/);
});

test("hosted reads and lookups use the same revision and have a bounded continuation",async t=>{
  const cwd=fixture(t), path="example.txt";
  writeFileSync(join(cwd,path),Array.from({length:250},(_,i)=>i+" found").join("\n"));
  for(const [tool,args] of [["lookup_file",{path,text:"found",context:0,limit:2}],["read_file",{path,limit:2}]]){
    const a=await runWorkspaceTool(tool,args,{cwd});
    const cursor=a.split("cursor ")[1];
    assert.ok(cursor);
    assert.match(await runWorkspaceTool(tool,{...args,cursor},{cwd}),/^3\t2 found/);
  }
  const aborted=AbortSignal.abort();
  await assert.rejects(lookupFile(join(cwd,path),"found",{signal:aborted}),/abort/i);
});

test("hosted navigation pages every occurrence exactly once and rejects stale cursors",async t=>{
  const cwd=fixture(t), path="large.mjs";
  const src=["const target = 42; // target", 'const text = "target";',
    ...Array.from({length:390},(_,i)=>"function show"+i+"() { return {target}; }")].join("\n");
  writeFileSync(join(cwd,path),src);
  const lookup=(mode,text,cursor)=>runWorkspaceTool("lookup_file",{path,mode,text,cursor},{cwd});
  assert.match(await lookup("symbol","show89"),/92\tfunction show89/);
  const first=await lookup("references","target");
  assert.match(first,/391 syntactic occurrences/);
  assert.equal(first,referencesText(cwd,path,"target"));
  const next=first.split("cursor ")[1];
  assert.ok(next);
  await assert.rejects(lookup("references","text",next),/changed/);
  await assert.rejects(lookup("references","absent",next),/changed/);
  let cursor, lines=[];
  do {
    const page=await lookup("references","target",cursor);
    lines.push(...Array.from(page.matchAll(/^(\d+):\d+ /gm),m=>Number(m[1])));
    cursor=page.split("cursor ")[1];
  } while(cursor);
  assert.deepEqual(lines,[1,...Array.from({length:390},(_,i)=>i+3)]);
  const outline=await lookup("outline","show");
  const more=outline.split("cursor ")[1];
  assert.ok(more);
  assert.match(await lookup("outline","show",more),/show1\d\d/);
  await assert.rejects(lookup("outline","show1",more),/changed/);
  writeFileSync(join(cwd,path),src.replace("42","43"));
  await assert.rejects(lookup("outline","show",more),/changed/);
  await assert.rejects(lookup("references","target",next),/changed/);
  assert.match(await lookup("references","target"),/target = 43/);
});

test("example lookups revalidate changed files and skip symlinks to other workspaces",t=>{
  const cwd=fixture(t), outside=fixture(t);
  const sample=join(cwd,"sample.mjs");
  writeFileSync(sample,"// needleXYZ()\n  needleXYZ(1);");
  writeFileSync(join(outside,"code.mjs"),"needleXYZ(2);");
  symlinkSync(join(outside,"code.mjs"),join(cwd,"escape.mjs"));
  assert.equal(examples(cwd,"needleXYZ"),"sample.mjs:2  needleXYZ(1);");
  writeFileSync(sample,"  needleXYZ(3);");
  assert.equal(examples(cwd,"needleXYZ"),"sample.mjs:1  needleXYZ(3);");
});

test("repeated clipped pages get one connection-local checkpoint and a full deliberate reread",t=>{
  const cwd=fixture(t), file="long.txt", a={cwd}, b={cwd};
  const call=(owner,args={})=>handle({id:1,method:"tools/call",params:{name:"ac_source",arguments:{file,...args}}},owner).result.content[0].text;
  writeFileSync(join(cwd,file),"many lines\n".repeat(400));
  const first=call(a), cursor=first.split("cursor ")[1];
  assert.ok(cursor);
  assert.equal(call(a),first);
  assert.equal(call(b),first);
  const checkpoint=call(a);
  assert.ok(checkpoint.length < first.length/4);
  assert.ok(checkpoint.includes(cursor));
  assert.equal(call(a),first);
  writeFileSync(join(cwd,"copy.txt"),"many lines\n".repeat(400));
  assert.equal(call(a),first);
  assert.equal(call(a,{file:"copy.txt"}),first);
  assert.match(call(a,{cursor}),/161\tmany lines/);
  assert.equal(call(a),first);
  assert.equal(call(a),first);
  writeFileSync(join(cwd,file),"new text\n".repeat(400));
  assert.match(call(a),/1\tnew text/);
});
