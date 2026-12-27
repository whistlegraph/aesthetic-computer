import test from "node:test";
import assert from "node:assert/strict";
import {execFileSync} from "node:child_process";
import {mkdirSync,mkdtempSync,readFileSync,rmSync,writeFileSync} from "node:fs";
import {tmpdir} from "node:os";
import {dirname,join} from "node:path";
import {headline,lander} from "../bin/fleet-land.mjs";
import {allowed,tests} from "../bin/fleet-project.mjs";

const rules = {ac:{allowed:allowed.ac,isTest:tests.ac},rax:{allowed:allowed.rax,isTest:tests.rax}};
const id = "7560c0bd4d5ee7ce";

// A knot with one game module, and the lander's own clone of it.
function setup(t) {
  const dir = mkdtempSync(join(tmpdir(),"fleet-land-"));
  t.after(()=>rmSync(dir,{recursive:true,force:true}));
  const sh = (cwd,...args)=>execFileSync("git",["-C",cwd,"-c","user.name=T","-c","user.email=t@localhost",...args],{encoding:"utf8"}).trim();
  const knot = join(dir,"knot"), seed = join(dir,"seed"), root = join(dir,"land");
  execFileSync("git",["init","-q","--bare","-b","main",knot]);
  execFileSync("git",["init","-q","-b","main",seed]);
  const put = (base,file,text)=>{ mkdirSync(dirname(join(base,file)),{recursive:true}); writeFileSync(join(base,file),text); };
  put(seed,"rax/hud-strips.mjs","export const ink = 1;\n");
  put(seed,"system/x.txt","x\n");
  sh(seed,"add","-A"); sh(seed,"commit","-qm","base");
  sh(seed,"remote","add","origin",knot); sh(seed,"push","-q","origin","main");
  execFileSync("git",["clone","-q",knot,root]);
  // The patch a worker would report: one game edit and its new regression.
  put(seed,"rax/hud-strips.mjs","export const ink = 2;\n");
  put(seed,"rax/test/hud-ink.test.mjs","import '../hud-strips.mjs';\n");
  sh(seed,"add","-A");
  const patch = sh(seed,"diff","--cached","--no-color")+"\n";
  sh(seed,"reset","-q","--hard");
  const calls = [];
  const queue = [{ask:{id,project:"rax",prox:"vuv",status:"deploying"},task:"Give  cancelled asks an ink",patch}];
  const work = {release:{
    next:async projects=>{ calls.push(["next",projects]); return queue.shift() ?? {}; },
    live:async value=>calls.push(["live",value]),
    back:async value=>{ calls.push(["back",value]); queue.push({ask:{id,project:"rax",prox:"vuv"},task:"t",patch}); },
    failed:async (value,reason)=>calls.push(["failed",value,reason]),
  }};
  const commit = async ({root,message,files})=>{
    sh(root,"add","--",...files); sh(root,"commit","-qm",message); sh(root,"push","-q","origin","main");
    return sh(root,"rev-parse","HEAD");
  };
  return {dir,knot,seed,root,sh,put,patch,calls,queue,work,commit};
}

test("a reviewed patch is checked on current main, committed, released and marked live",async t=>{
  const s = setup(t), seen = [];
  // Another machine pushed since the worker's base: the lander builds on it.
  s.put(s.seed,"system/x.txt","y\n"); s.sh(s.seed,"commit","-qam","later"); s.sh(s.seed,"push","-q","origin","main");
  const land = lander({work:s.work,root:s.root,projects:["rax"],rules,commit:s.commit,
    check:async ({tests,files})=>seen.push(["check",tests,files,readFileSync(join(s.root,"rax/hud-strips.mjs"),"utf8")]),
    deploy:async ({files,rev})=>seen.push(["deploy",files,rev])});
  assert.equal(await land.once(),true);
  const head = s.sh(s.knot,"rev-parse","main");
  assert.deepEqual(seen,[["check",["rax/test/hud-ink.test.mjs"],["rax/hud-strips.mjs","rax/test/hud-ink.test.mjs"],"export const ink = 2;\n"],
    ["deploy",["rax/hud-strips.mjs","rax/test/hud-ink.test.mjs"],head]]);
  assert.equal(s.sh(s.knot,"log","-1","--format=%s","main"),"Rax: Give cancelled asks an ink (Aesel vuv 7560c0)");
  assert.equal(s.sh(s.knot,"show","main:system/x.txt"),"y");
  assert.deepEqual(s.calls,[["next",["rax"]],["live",id]]);
  assert.equal(await land.once(),false);
});

test("a release that fails is tried again from main without a second commit",async t=>{
  const s = setup(t);
  let deploys = 0;
  const land = lander({work:s.work,root:s.root,rules,commit:s.commit,check:async()=>{},retryMs:1,
    deploy:async()=>{ if (!deploys++) throw Object.assign(Error(),{reason:"release"}); }});
  await land.once();
  await land.once();
  assert.deepEqual(s.calls.map(c=>c[0]),["next","back","next","live"]);
  assert.equal(s.sh(s.knot,"rev-list","--count","main"),"2");
  assert.equal(deploys,2);
});

test("a patch outside the worker's files, or one that no longer fits, never reaches the knot",async t=>{
  const s = setup(t);
  const land = options=>lander({work:s.work,root:s.root,rules,commit:s.commit,check:async()=>{},deploy:async()=>{},...options});
  const outside = s.patch.replaceAll("rax/hud-strips.mjs","rax/server.mjs");
  for (const patch of [outside,s.patch.replaceAll("rax/","slab/bin/"),s.patch.split("diff --git").slice(0,2).join("diff --git")]) {
    s.queue.length = 0;
    s.queue.push({ask:{id,project:"rax",prox:"vuv"},task:"t",patch});
    await land().once();
    assert.deepEqual(s.calls.at(-1),["failed",id,"scope"]);
  }
  s.put(s.seed,"rax/hud-strips.mjs","export const ink = 3;\n"); s.sh(s.seed,"commit","-qam","moved"); s.sh(s.seed,"push","-q","origin","main");
  s.queue.push({ask:{id,project:"rax",prox:"vuv"},task:"t",patch:s.patch});
  await land().once();
  assert.deepEqual(s.calls.at(-1),["failed",id,"stale"]);
  s.queue.push({ask:{id,project:"rax",prox:"vuv"},task:"t",patch:s.patch});
  s.sh(s.seed,"revert","--no-edit","HEAD"); s.sh(s.seed,"push","-q","origin","main");
  await land({check:async()=>{ throw Object.assign(Error(),{reason:"regression"}); }}).once();
  assert.deepEqual(s.calls.at(-1),["failed",id,"regression"]);
  assert.equal(s.sh(s.knot,"log","-1","--format=%s","main").startsWith("Revert"),true);
});

test("a commit subject is the request's first sentence, cut at a word",()=>{
  assert.equal(headline("  Give cancelled asks\n an ink. Add a regression for it. "),"Give cancelled asks an ink");
  const long = headline("In hud-strips.mjs give the cancelled state of askRows the same ink color as stopped (0xff997a), keeping the labels intact");
  assert.equal(long,"In hud-strips.mjs give the cancelled state of askRows the same ink color as stopped (0xff997a),…");
  assert.equal(headline("x".repeat(200)).length,97);
});
