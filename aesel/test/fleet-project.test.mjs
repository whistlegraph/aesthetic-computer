import assert from "node:assert/strict";
import {execFileSync} from "node:child_process";
import {mkdir,mkdtemp,readFile,rm,writeFile} from "node:fs/promises";
import {tmpdir} from "node:os";
import {dirname,join} from "node:path";
import {createServer} from "node:net";
import {once} from "node:events";
import test from "node:test";
import {isolatedCheck,loadSnapshot,projectWorker,publicSnapshot} from "../bin/fleet-project.mjs";

const ac = "public/aesthetic.computer/lib/prompt-layout.mjs";
const game = "radio-field.mjs";
const source = "export const size = 1;\n";
const files = {ac:"system/"+ac,rax:"rax/"+game};
const support = {ac:"system/public/aesthetic.computer/lib/aesel-work.mjs",rax:"rax/bin/ask-node.mjs"};
const toJson = body=>({text:JSON.stringify(body)});

test("test requests share no sockets and only return bounded sandbox labels",async t=>{
  const dir=await mkdtemp(join(tmpdir(),"aesel-"));
  const socketPath=join(dir,"check.sock");
  const server=createServer({allowHalfOpen:true},socket=>{
    let body="";
    socket.on("error",()=>{});
    socket.on("data",chunk=>{body+=chunk;});
    socket.on("end",()=>{
      const {reply}=JSON.parse(body);
      socket.end(reply+"\n");
    });
  });
  t.after(async()=>{ server.close(); await rm(dir,{recursive:true,force:true}); });
  server.listen(socketPath);
  await once(server,"listening");
  const run=(reply,signal)=>isolatedCheck({reply},signal,{socketPath});
  const labels=["syntax","passed","reproduced","inconclusive"];
  assert.deepEqual(await Promise.all(labels.map(label=>run(label))),labels);
  for (const bad of ["passed\nprivate","ok","x".repeat(1000),""])
    await assert.rejects(run(bad),{reason:"capacity",message:"capacity"});
  await assert.rejects(run("passed",AbortSignal.abort()),{reason:"capacity"});
  await assert.rejects(isolatedCheck({},undefined,{socketPath:join(dir,"missing")}),{reason:"capacity"});
});

async function setup(t) {
  const dir = await mkdtemp(join(tmpdir(),"aesel-sources-"));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const git = (args,input)=>execFileSync("git",args,{cwd:dir,encoding:"utf8",input,env:{
    PATH:process.env.PATH,GIT_CONFIG_NOSYSTEM:"1",GIT_CONFIG_GLOBAL:"/dev/null"}});
  git(["init","-q"]);
  const put = async (path,text)=>{
    await mkdir(dirname(join(dir,path)),{recursive:true});
    await writeFile(join(dir,path),text);
  };
  for (const path of Object.values(files)) await put(path,source);
  for (const path of Object.values(support)) await put(path,"// fixture only");
  for (const path of ["system/env.mjs","system/public/aesthetic.computer/lib/auth.mjs",
    "rax/server.mjs","system/netlify/functions/token.mjs","vault/secret.mjs"])
    await put(path,"private");
  git(["add","."]);
  git(["-c","user.email=test@example.invalid","-c","user.name=Test","commit","-qm","base"]);
  await put(files.ac,"uncommitted");
  const snapshot = publicSnapshot(dir);
  assert.deepEqual(snapshot.ac,[[ac,source]]);
  assert.deepEqual(snapshot.rax,[[game,source]]);
  for (const project of ["ac","rax"]) assert.deepEqual(snapshot.fixtures[project],[[support[project],"// fixture only"]]);
  await put(files.ac,source);
  const path = join(dir,"pack.json");
  await put("pack.json",JSON.stringify(snapshot));
  const pack = await loadSnapshot(path);
  const job = {workspace:dir,task:"Set the size to two",project:"ac",signal:new AbortController().signal,phase:()=>{}};
  return {git,dir,pack,job,put,snapshot,path};
}

function edits(project) {
  const file = project==="ac"?ac:game;
  const testFile = project==="ac"?"tests/prompt-size.test.mjs":"test/radio-size.test.mjs";
  return [{file,before:"size = 1",after:"size = 2"}, {file:testFile,before:"",
    after:'import test from "node:test";\nimport assert from "node:assert/strict";\nimport {size} from "../'+file+'";\ntest("size",()=>assert.equal(size,2));\n'}];
}

for (const project of ["ac","rax"]) {
  test(project+" uses a pinned public tree and produces a patch applicable from the repo root",async t=>{
    const {pack,job,git,dir} = await setup(t);
    const phases=[],checks=[];
    const proposals = edits(project);
    const turn = async ({content,call,tools})=>{
      assert.deepEqual(tools.map(t=>t.name),[project+"_search",project+"_read"]);
      assert.deepEqual(content.writable,[proposals[0].file]);
      assert.match(call(project+"_read",{file:proposals[0].file,start:1,end:1}),/size = 1/);
      assert.throws(()=>call(project+"_read",{file:support[project].split("/").slice(1).join("/"),start:1,end:1}));
      assert.equal(call(project+"_search",{text:"fixture only"}),"No matches");
      assert.throws(()=>call(project+"_read",{file:"../secret",start:1,end:1}));
      return content.patch?toJson({approve:true,reason:""}):toJson({edits:proposals});
    };
    const check = async ({test,sources,changed,fixtures})=>{
      assert.deepEqual(fixtures,[[support[project],"// fixture only"]]);
      assert.equal(test,proposals[1].file);
      assert.equal(new Map(sources).get(test),proposals[1].after);
      checks.push(changed);
      return new Map(sources).get(proposals[0].file)===source?"reproduced":"passed";
    };
    const result = await projectWorker({pack,turn,check})({...job,project,phase:s=>phases.push(s)});
    assert.deepEqual(phases,["reviewing","testing"]);
    assert.deepEqual(checks,[proposals.map(p=>p.file),[proposals[1].file]]);
    assert.equal(result.base,pack.base);
    assert.equal(result.checks,4);
    git(["apply","--check","-"],result.patch);
    git(["apply","-"],result.patch);
    assert.match(await readFile(join(dir,files[project]),"utf8"),/size = 2/);
    assert.equal(await readFile(join(dir,project==="ac"?"system":"rax",proposals[1].file),"utf8"),proposals[1].after);
  });
}

test("sandbox fixtures reject unknown paths, malformed records and duplicates",async t=>{
  const {put,snapshot,path} = await setup(t);
  for (const project of ["ac","rax"]) {
    const fixture = snapshot.fixtures[project][0];
    for (const rows of [null,[null],[[...fixture,"extra"]],[[fixture[0],"\0"]],[fixture,fixture],
        [["rax/server.mjs",""]],[["system/../vault/secret.mjs",""]]]) {
      await put("pack.json",JSON.stringify({...snapshot,fixtures:{...snapshot.fixtures,[project]:rows}}));
      await assert.rejects(loadSnapshot(path),{reason:"scope"});
    }
  }
});

test("release preflight resolves browser aliases and catches a missing dependency without running source",()=>{
  const worker = new URL("../bin/fleet-worker.mjs",import.meta.url).href;
  execFileSync(process.execPath,["--experimental-vm-modules","--experimental-import-meta-resolve",
    "--disable-warning=ExperimentalWarning","--input-type=module","-e",`
      import assert from "node:assert/strict";
      import {verifyImports} from ${JSON.stringify(worker)};
      const pack = {
        ac:new Map([["public/aesthetic.computer/disks/prompt.mjs",'throw Error("must never execute")']]),
        rax:new Map([["view.mjs",'import "./ac/lib/num.mjs?v=123";'],["hud-strips.mjs",""],["sfx.mjs",""]]),
        fixtures:{ac:[],rax:[]},
      };
      await assert.rejects(verifyImports(pack),/Missing rax sandbox import: system.*lib.*num/);
      pack.fixtures.rax.push(["system/public/aesthetic.computer/lib/num.mjs",'throw Error("must never execute")']);
      await verifyImports(pack);
    `]);
});

test("each correction is independently reviewed and an inconclusive baseline never passes",async t=>{
  const {pack,job} = await setup(t);
  const events=[];
  const turn = async ({content})=>{
    events.push(content.patch?"review":content.revision?"repair":"implement");
    return content.patch?toJson({approve:true,reason:""}):toJson({edits:edits("ac")});
  };
  const check = async ({changed})=>changed.length===1?"inconclusive":"passed";
  await assert.rejects(projectWorker({pack,turn,check})(job),{reason:"regression"});
  assert.deepEqual(events,["implement","review","repair","review"]);
});

test("bad packs, disallowed edits, and a rejected review cannot reach a test runner",async t=>{
  const {dir,pack,job,put,snapshot,path} = await setup(t);
  assert.throws(()=>publicSnapshot(dir,"--help"),{reason:"scope"});
  for (const rows of [[["../file.mjs",""]],[[ac,"\0"]],[[ac,"a"],[ac,"b"]]]) {
    await put("pack.json",JSON.stringify({...snapshot,ac:rows}));
    await assert.rejects(loadSnapshot(path),{reason:"scope"});
  }
  const check = async ()=>assert.fail("unexpected sandbox call");
  for (const file of ["../lib.mjs","lib/auth.mjs","public/aesthetic.computer/disks/unknown.mjs","tests/../../evil.test.mjs"]) {
    const proposal = edits("ac");
    proposal[0].file=file;
    const turn = async ()=>toJson({edits:proposal});
    await assert.rejects(projectWorker({pack,turn,check})(job),{reason:"scope"});
  }
  const turn = async ({content})=>toJson(content.patch?{approve:false,reason:"scope"}:{edits:edits("ac")});
  await assert.rejects(projectWorker({pack,turn,check})(job),{reason:"review"});
});
