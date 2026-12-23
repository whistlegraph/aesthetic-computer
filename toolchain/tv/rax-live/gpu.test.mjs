import assert from "node:assert/strict";
import test from "node:test";
import { chmod, mkdir, mkdtemp, readFile, rm, stat, writeFile } from "node:fs/promises";
import { generateKeyPairSync, verify } from "node:crypto";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { execFileSync } from "node:child_process";
import { cameraArchive, createGpu, credentials, privateTrial, previewCommand } from "./gpu.mjs";

test("a one-off private preview checks its path first, captures without publishing, and deletes the rental", async t=>{
  assert.match(previewCommand,/RAX_TV_CHAT=off node full-client\.mjs preview pipe:1$/);
  assert.doesNotMatch(previewCommand,/--publish|relay|gpu-worker|\blive\b/);
  const dir=await mkdtemp(join(tmpdir(),"rax-trial-"));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const video=Buffer.from("464c5601050000000900000000","hex");
  for (const state of ["ok","cancel","bad","lost","setup","cleanup","existing","path"]) {
    const path=state==="path" ? "relative.flv" : join(dir,state+".flv");
    if (state==="existing") await writeFile(path,"original");
    const calls=[],cancel=new AbortController();
    const gpu={
      async acquire(){calls.push("order");if(state==="cancel")cancel.abort();if(state==="setup")throw Error();},
      async preview(signal,started){
        calls.push("preview");started();assert.equal(signal,cancel.signal);
        if(state==="lost")throw Error();
        return state==="bad" ? Buffer.from("bad") : video;
      },
      async release(){calls.push("release");if(state==="cleanup")throw Error();},
    };
    const job=privateTrial(path,{gpu,log:()=>{},signal:cancel.signal});
    if(state==="ok") await job; else await assert.rejects(job);
    assert.deepEqual(calls,["existing","path"].includes(state) ? [] :
      ["setup","cancel"].includes(state) ? ["order","release"] : ["order","preview","release"]);
    if (state==="ok") {
      assert.deepEqual(await readFile(path),video);
      assert.equal((await stat(path)).mode & 0o777,0o600);
    } else if(state==="existing") assert.equal(await readFile(path,"utf8"),"original");
    else if(state!=="path") await assert.rejects(stat(path),{code:"ENOENT"});
  }
});

test("the resident coordinator can sign only private, scoped challenges with its local key",async t=>{
  const home = await mkdtemp(join(tmpdir(),"rax-operator-"));
  t.after(()=>rm(home,{recursive:true,force:true}));
  const {privateKey,publicKey} = generateKeyPairSync("ed25519");
  const dir = join(home,".config/rax-live");
  const path = join(dir,"eye.pem");
  await mkdir(dir,{recursive:true,mode:0o700});
  await writeFile(path,privateKey.export({type:"pkcs8",format:"pem"}),{mode:0o600});
  const sign = domain=>execFileSync(process.execPath,["--input-type=module","-e",
    'const {signChallenge}=await import(process.argv[1]);process.stdout.write(await signChallenge("c".repeat(48),process.argv[2]))',
    new URL("./live-sign.mjs",import.meta.url).href,domain],{
    env:{HOME:home,RAX_TV_ON_RELAY:"1",PATH:""},stdio:["ignore","pipe","pipe"],encoding:"utf8",
  });
  for (const domain of ["tv-control","tiktok"]) {
    const message = Buffer.from("rax:"+domain+":"+"c".repeat(48));
    assert.ok(verify(null,message,publicKey,Buffer.from(sign(domain),"base64")));
  }
  assert.throws(()=>sign("other"));
  await chmod(path,0o644);
  assert.throws(()=>sign("tv-control"));
});

test("the upload has only camera code and no relay, order, tests or environment files",async()=>{
  const archive = await cameraArchive();
  const paths = execFileSync("tar",["-tf","-"],{input:archive,encoding:"utf8"}).trim().split("\n");
  assert.equal(paths.length,20);
  assert.ok(paths.includes("toolchain/tv/rax-live/live-shop.mjs"));
  assert.ok(paths.includes("rax/film/camera.mjs"));
  assert.ok(paths.includes("toolchain/tv/rax-live/gpu-worker.mjs"));
  assert.ok(paths.includes("toolchain/tv/rax-live/full-client.mjs"));
  for (const file of paths) assert.match(file,
    /^(rax\/film\/camera\.mjs|toolchain\/tv\/rax-live\/(gpu-setup|gpu-(worker|browser)\.mjs|full-client\.mjs|live-[a-z]+\.mjs))$/);
});

test("an identity must match its registered public key before a rental",async t=>{
  const dir = await mkdtemp(join(tmpdir(),"rax-test-key-"));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  const identity = join(dir,"test");
  execFileSync("ssh-keygen",["-q","-t","ed25519","-N","","-f",identity]);
  const config = {RAX_TV_GPU_KEY_ID:"123",RAX_TV_GPU_IDENTITY:identity};
  const pub = await readFile(identity+".pub","utf8");
  const api = async (...args)=>{
    assert.deepEqual(args,["compute","ssh-key","get","123"]);
    return [{id:123,public_key:pub}];
  };
  assert.deepEqual(await credentials(config,api),{key:"123",identity});
  await assert.rejects(credentials({...config,RAX_TV_GPU_IDENTITY:"not-absolute"},api));
  await assert.rejects(credentials(config,async()=>[{id:123,public_key:"ssh-ed25519 unrelated"}]));
});

test("the worker needs a positive GPU probe, a private host pin and a fresh lease",async()=>{
  const stages = [];
  const signal = new AbortController().signal;
  let attempts = 0, deleted = 0, sent, hosts;
  const gpu = createGpu({
    auth:async()=>({key:"123",identity:"/test-key"}),
    lease:{
      create:async ({key,stage})=>{
        assert.equal(key,"123");
        stage("ordering");
        stage("booting");
        return {address:"192.0.2.4",id:789};
      },
      release:async()=>{deleted++;},
    },
    archive:async()=>Buffer.from("camera"),
    wait:async()=>{},
    probe:async (exe,args)=>{
      assert.equal(exe,"ssh");
      assert.equal(args.at(-2),"root@192.0.2.4");
      assert.equal(args.at(-1),"true");
      assert.ok(args.includes("-oForwardAgent=no"));
      assert.ok(args.includes("-oIdentitiesOnly=yes"));
      if(!attempts++)throw Error("not booted");
    },
    setup:async(args,id,bytes,token)=>{
      assert.equal(token,signal);
      assert.equal(id,789);
      assert.equal(bytes.toString(),"camera");
      hosts = args.find(item=>item.startsWith("-oUserKnownHostsFile=")).split("=")[1];
      assert.equal((await stat(join(hosts,".."))).mode & 0o777,0o700);
      return {stdout:"RTX camera ready\n"};
    },
    launch:(exe,args)=>{sent=[exe,args];return "source";},
    bridge:source=>({source}),
  });
  assert.throws(()=>gpu.launch());
  await gpu.acquire({signal,stage:s=>stages.push(s)});
  assert.deepEqual(stages,["ordering","booting","preparing"]);
  assert.equal(attempts,2);
  assert.deepEqual(gpu.launch(),{source:"source"});
  assert.match(sent[1].at(-1),/runuser -u rax -- node gpu-worker\.mjs (incoming|off)$/);
  gpu.launch({relayChat:true});
  assert.match(sent[1].at(-1),/runuser -u rax -- node gpu-worker\.mjs (relay|off)$/);
  gpu.launch({studio:true,density:"720"});
  assert.match(sent[1].at(-1),/runuser -u rax -- node gpu-worker\.mjs studio 720$/);
  assert.throws(()=>gpu.launch({manual:true}),/studio/);
  gpu.launch({density:"720",unattended:true});
  assert.match(sent[1].at(-1),/gpu-worker\.mjs (incoming|off) 720 --unattended$/);
  assert.throws(()=>gpu.launch({studio:true,unattended:true}),/unattended/);
  gpu.launch({studio:true,density:"720",manual:true});
  assert.match(sent[1].at(-1),/gpu-worker\.mjs studio 720 --until-cut$/);
  assert.ok(sent[1].includes("-oUserKnownHostsFile="+hosts));
  await gpu.release();
  assert.equal(deleted,1);
  await assert.rejects(stat(join(hosts,"..")),{code:"ENOENT"});
  assert.throws(()=>gpu.launch());
});
