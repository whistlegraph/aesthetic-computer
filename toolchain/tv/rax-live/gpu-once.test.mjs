import assert from "node:assert/strict";
import { execFile, execFileSync, spawn } from "node:child_process";
import { once } from "node:events";
import { mkdir, mkdtemp, readFile, readdir, rm, symlink, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import test from "node:test";
import { promisify } from "node:util";
import { parseQuality, parseTiming, roomReport, verifiedKey, remoteSession } from "./gpu-once.mjs";
import { relayCommand } from "./gpu-show.mjs";
import { relayArchive } from "./gpu.mjs";

const run = promisify(execFile);
const cwd = import.meta.dirname;
const name = "rax-tv-"+"a".repeat(24);

test("a disconnected but public room still needs the operator in LIVE Center",async()=>{
  assert.deepEqual(await roomReport(async()=>false),{public:false});
  const online=await roomReport(async()=>true);
  assert.equal(online.public,true);
  assert.equal(online.action,"end-in-live-center");
  const unknown=await roomReport(async()=>{throw Error("offline");});
  assert.equal(unknown.public,null);
  assert.equal(unknown.action,"verify-in-live-center");
});

test("only a fresh relay reader overrides GPU chat and no payloads escape status",()=>{
  const camera = "Camera 25 fps audio gap\nCamera 30 fps audio ok\nChat lost";
  const reader = camera+'\n{"at":10000,"state":"incoming","message":"discard"}';
  assert.deepEqual(parseQuality(reader,15000),{fps:30,audio:"ok",chat:"incoming",chatSource:"jasellite"});
  for (const clock of [22000,-3000])
    assert.deepEqual(parseQuality(reader,clock),{fps:30,audio:"ok",chat:"lost"});
  assert.deepEqual(parseQuality("Camera 90 fps audio gap\nChat both\n{"),{fps:null,audio:"gap",chat:null});
});

test("timing samples never combine two shows or expose journal text",()=>{
  const a = "a".repeat(32), b = "b".repeat(32);
  const event = (id,MESSAGE)=>JSON.stringify({_SYSTEMD_INVOCATION_ID:id,MESSAGE});
  const data = [event(a,"1.0s ordering"),event(a,"10.0s TikTok public"),
    event(b,"1.1s ordering"),"unavailable",event(b,"10.9s ready"),event(b,"11.2s handoff"),
    event(b,"13.1s private content"),event(b,"42.1s GPU deletion verified in 3.2s"),
    event(b,"44.5s temporary key removed"),event(b,"123.4s live private")].join("\n");
  assert.deepEqual(parseTiming(data),{order:1.1,ready:10.9,handoff:11.2,delete:3.2,clean:44.5});
  assert.deepEqual(parseTiming(data,a),{order:1,public:10});
  assert.equal(parseTiming(data,"c".repeat(32)),undefined);
});

test("key removal requires one matching positive id, show name and public key",()=>{
  const key = {id:54,name,public_key:"ssh-ed25519 AAAA test"};
  assert.equal(verifiedKey([key],name,"ssh-ed25519 AAAA other-comment"),"54");
  assert.equal(verifiedKey([{...key,name:"someone-else"}],name,key.public_key),undefined);
  for (const keys of [null,[key,key],[{...key,id:-1}],[{...key,public_key:"ssh-ed25519 BBBB"}]])
    assert.throws(()=>verifiedKey(keys,name,key.public_key));
  assert.throws(()=>verifiedKey([key],"../other",key.public_key));
  assert.throws(()=>verifiedKey([key],name,undefined));
});

test("the relay bundle contains the bridge and camera but excludes operator state",async()=>{
  const files = execFileSync("tar",["-tf","-"],{input:await relayArchive(),encoding:"utf8"}).trim().split("\n");
  assert.equal(files.length,26);
  for (const f of ["gpu-show.mjs","gpu.mjs","live-chat.mjs","gpu-camera.mjs","studio.mjs","relay.py"])
    assert.ok(files.includes("toolchain/tv/rax-live/"+f));
  assert.ok(files.every(f=>!/(?:\.env|identity|\.pem|\.pub|\.json|gpu-once|test|^\/|\.\.)/.test(f)));
});

// Exercise the real CLI, tar staging, lease journal, interrupts and release.
// PATH has no host SSH, doctl, systemd, agent, profile or network client.
async function rig(t) {
  const home = await mkdtemp(join(tmpdir(),"rax-operator-"));
  t.after(()=>rm(home,{recursive:true,force:true}));
  const bin = join(home,"bin"), state = join(home,".local/state/rax-tv");
  await mkdir(bin);
  await mkdir(state,{recursive:true,mode:0o700});
  for (const tool of ["tar","date","dirname","readlink","mkdir","flock"])
    await symlink("/usr/bin/"+tool,join(bin,tool));
  await symlink(process.execPath,join(bin,"node"));
  const fixture = {LiveRoom:{liveRoomUserInfo:{user:{uniqueId:"whistlegraph",id:"6747493538319287301"},
    liveRoom:{status:2,streamId:"1"}}}};
  const stub = join(home,"room.mjs");
  await writeFile(stub,"globalThis.fetch=async()=>new Response("+JSON.stringify(
    '<script id="SIGI_STATE">'+JSON.stringify(fixture)+'</script>')+");");
  const program = String.raw`
    const fs = require("node:fs");
    const args = process.argv.slice(2), action = args.slice(0,3).join(" ");
    const base = process.env.HOME+"/";
    const exists = n => fs.existsSync(base+n);
    const read = n => JSON.parse(fs.readFileSync(base+n));
    const save = (n,data) => fs.writeFileSync(base+n,JSON.stringify(data));
    const record = value => fs.appendFileSync(base+"events",value+"\n");
    function reply(data,code=0) {
      if(data!==undefined) fs.writeSync(1,typeof data==="string"?data+"\n":JSON.stringify(data)+"\n");
      process.exit(code);
    }
    if (tool==="systemctl") {
      if(args.includes("is-active")) reply(undefined,1);
      if(args.includes("ActiveState")) reply(process.env.FIXTURE_IDLE?"inactive":"active");
      if(args.includes("InvocationID")) reply("a".repeat(32));
    }
    if (tool==="systemd-run") {
      save("launch",args);
      reply();
    }
    if (tool==="journalctl") reply("");
    if (tool==="ssh") {
      if (!args.includes("jasellite")) process.exit(9);
      const input = fs.readFileSync(0);
      if(args.at(-1).startsWith("tar -xf")) {
        record("archive");
        if(input.length<10000) process.exit(9);
        reply();
      }
      const script = input.toString();
      if (script.includes("studio.py check")) record("studio-inputs");
      if(script.includes("ssh-keygen")) {
        const name = script.match(/rax-tv-[0-9a-f]{24}/)[0];
        reply("ssh-ed25519 AAAA "+name);
      }
      if(script.includes("systemd-run")) {
        if(!script.includes("RAX_TV_UNATTENDED="+(process.env.RAX_TV_UNATTENDED==="1" && !process.env.FIXTURE_STUDIO?"1":"0")+" ")) process.exit(8);
        if(!script.includes("RAX_TV_DENSITY=720") ||
            !script.includes("RAX_TV_CHAT="+(process.env.FIXTURE_STUDIO?"off":"incoming")))
          process.exit(8);
        if(process.env.FIXTURE_STUDIO &&
           !script.includes(" --studio "+process.env.FIXTURE_STUDIO)) process.exit(8);
        const manual=process.env.FIXTURE_MANUAL==="yes";
        if (script.includes("RuntimeMaxSec=infinity")!==manual ||
            script.includes(" until-cut --studio ")!==manual) process.exit(8);
        record("camera");
      }
      if(script.includes("touch go") && script.includes("/tiktok.go") && script.includes("/stop")) {
        save("go",true);record("studio-go");
      }
      if(script.startsWith("touch ")) {save("go",true);record("handoff");}
      if(script.includes("echo stopped")) reply(exists("go")?"live":"ready");
      if(script.includes("rm -rf --")) record("forget");
      reply();
    }
    if (tool==="doctl") {
      if (args[0]==="account") reply([{status:"active",team:{uuid:"fixture"}}]);
      if (action==="compute size list") reply([{slug:"gpu-4000adax1-20gb",available:true,price_hourly:0.76}]);
      if (action==="compute image get") reply([{slug:"gpu-h100x1-base",public:true,status:"available",regions:["tor1"]}]);
      if (action==="compute ssh-key import") {
        const pub = fs.readFileSync(args[args.indexOf("--public-key-file")+1],"utf8");
        save("key",{name:args[3],public_key:pub,id:456});
        record("register");
        reply([read("key")]);
      }
      if(action==="compute ssh-key list") reply(exists("key")?[read("key")]:[]);
      if(action==="compute ssh-key delete" && args[3]==="456") {
        if(exists("machine")) process.exit(9);
        if(process.env.FIXTURE_DELETE==="refused") process.exit(1);
        record("unregister");fs.unlinkSync(base+"key");
        reply(undefined,process.env.FIXTURE_DELETE==="lost"?1:0);
      }
      if(action==="compute droplet list") reply(exists("machine")?[read("machine")]:[]);
      if(action==="compute droplet create") {
        if(args[3]!==read("key").name.replace("rax-tv-","rax-rtx-")) process.exit(8);
        record("order");
        save("machine",{name:args[3],id:123,size_slug:"gpu-4000adax1-20gb",tags:["rax-live-rtx"],
          region:{slug:"tor1"},status:"active",networks:{v4:[{type:"public",ip_address:"192.0.2.1"}]}});
        reply([read("machine")]);
      }
      if(action==="compute droplet get" && args[3]==="123") {
        if(exists("machine")) reply([read("machine")]);
        record("verified");
        reply({errors:[{detail:"GET https://api.digitalocean.com/v2/droplets/123: 404 removed"}]},1);
      }
      if(action==="compute droplet delete" && args[3]==="123") {
        record("delete");fs.unlinkSync(base+"machine");reply();
      }
    }
    process.exit(9);
  `;
  for (const tool of ["ssh","doctl","systemctl","systemd-run","journalctl"])
    await writeFile(join(bin,tool),"#!"+process.execPath+"\nconst tool="+JSON.stringify(tool)+";\n"+program,{mode:0o700});
  const options={cwd,env:{HOME:home,PATH:bin,NODE_OPTIONS:"--import="+stub}};
  const cli = (...args)=>run("/bin/bash",["./rax-tv",...args],{...options,timeout:5000});
  return {home,state,options,cli};
}

for(const mode of ["timed","manual","server"]) test("a "+mode+" studio order stays bound to its relay",async t=>{
  const manual=mode==="manual";
  const studio="b".repeat(20);
  for(const id of ["",null,"../relay","a".repeat(21)]) {
    assert.throws(()=>remoteSession({studio:id}));
    assert.throws(()=>relayCommand("/tmp/operator",id));
  }
  assert.throws(()=>remoteSession({studio,presence:true}));
  const command=relayCommand("/tmp/operator",studio);
  assert.match(command[1],/saved-inputs/);
  assert.match(command[1],/studio\.py live/);
  assert.doesNotMatch(command[1],/relay\.py live/);
  assert.ok(command.at(-1).endsWith("/studio-"+studio));
  const {options,home,state}=await rig(t);
  options.env.FIXTURE_STUDIO=studio;
  if (mode==="server") options.env.FIXTURE_SERVER="yes";
  if (manual) {
    options.env.FIXTURE_MANUAL="yes";
    options.env.FIXTURE_DELETE="lost";
  }
  const program=`
    import assert from "node:assert/strict";
    import {remoteSession,recover} from "./gpu-once.mjs";
    const studio=process.env.FIXTURE_STUDIO, signal=new AbortController().signal;
    const deferLaunch=process.env.FIXTURE_SERVER==="yes";
    const gpu=remoteSession({studio,deferLaunch});
    assert.throws(()=>remoteSession({deferLaunch:true}));
    await assert.rejects(gpu.activate(signal));
    await assert.rejects(remoteSession().acquire({signal,until:"until-cut"}));
    await assert.rejects(gpu.acquire({signal,until:null}));
    await assert.rejects(gpu.acquire({signal,until:"until-cut",handoff:true}));
    try {
      await gpu.acquire({signal,until:process.env.FIXTURE_MANUAL==="yes"?"until-cut":Date.now()+300000});
      if (deferLaunch) {
        const {readFile}=await import("node:fs/promises");
        assert.doesNotMatch(await readFile(process.env.HOME+"/events","utf8"),/camera/);
      }
      await assert.rejects(recover("e".repeat(20)));
      await assert.rejects(recover());
      await assert.rejects(gpu.activate(signal));
      await gpu.waitReady(signal);
      await assert.rejects(gpu.activate(AbortSignal.abort()));
      await gpu.activate(signal);
      await assert.rejects(gpu.activate(signal));
      assert.equal(await gpu.status(),"live");
    } finally { await gpu.release(); }
    await recover(studio);
  `;
  await run(process.execPath,["--input-type=module","-e",program],{...options,timeout:15000});
  const events=(await readFile(join(home,"events"),"utf8")).trim().split("\n");
  assert.deepEqual(events,["studio-inputs","archive","register","order","camera","studio-go",
    "delete","verified","unregister","forget"]);
  assert.deepEqual(await readdir(state),[]);
});

test("a refused key removal preserves recovery state until absence is confirmed",async t=>{
  const {options,home,state}=await rig(t);
  const program=`
    import assert from "node:assert/strict";
    import {remoteSession,recover} from "./gpu-once.mjs";
    const gpu=remoteSession();
    await gpu.acquire({signal:new AbortController().signal,until:Date.now()+300000});
    process.env.FIXTURE_DELETE="refused";
    await assert.rejects(gpu.release(),/still registered/);
    delete process.env.FIXTURE_DELETE;
    await recover();
  `;
  await run(process.execPath,["--input-type=module","-e",program],{...options,timeout:15000});
  const events=(await readFile(join(home,"events"),"utf8")).trim().split("\n");
  assert.deepEqual(events,["archive","register","order","camera","delete","verified","unregister","forget"]);
  assert.deepEqual(await readdir(state),[]);
});

test("only explicit, bounded paid commands reach systemd and operator guards prevent overlap",async t=>{
  const {cli,home,state} = await rig(t);
  for (const args of [["remote"],["remote","45m"],["remote","--publish","1m"],
    ["remote","--publish","3 hours"],["remote-stop","now"],["remote-cleanup","--all"]])
    await assert.rejects(cli(...args));
  await assert.rejects(readFile(join(home,"launch")),{code:"ENOENT"});
  const before = Date.now();
  await cli("remote","--publish","45m");
  const args = JSON.parse(await readFile(join(home,"launch")));
  assert.equal(args.at(-1),"none");
  assert.equal(args.at(-3),"--remote-show");
  assert.ok(+args.at(-2)>=before+2700000 && +args.at(-2)<=Date.now()+2700000);
  assert.ok(args.includes("--property=Restart=no"));
  await writeFile(join(state,"remote-show.json"),"{}");
  for (const args of [["remote","--publish","45m"],["start"],["switch"],["follow","--publish"],
    ["follow","--remote","--publish"],
    ["gpu-preview","--rent","/tmp/skip.flv"],["gpu-cleanup"]])
    await assert.rejects(cli(...args),/remote-status/);
});

test("public confirmation then SIGTERM releases the single order and its temporary key", {timeout:18000}, async t=>{
  const {home,state,options} = await rig(t);
  const worker = spawn(process.execPath,["gpu-once.mjs","--publish",String(Date.now()+300000),"none"],options);
  t.after(()=>worker.kill("SIGKILL"));
  let log="",errors="",stopped=false;
  worker.stderr.on("data",s=>errors+=s);
  worker.stdout.on("data",s=>{
    log+=s;
    if(!stopped && log.includes("TikTok public")) {stopped=true;worker.kill("SIGTERM");}
  });
  const [code] = await once(worker,"exit");
  assert.equal(code,0,errors+" "+log);
  assert.ok(stopped);
  assert.match(log,/releasing[\s\S]*GPU deletion verified[\s\S]*temporary key removed/);
  assert.deepEqual((await readFile(join(home,"events"),"utf8")).trim().split("\n"),
    ["archive","register","order","camera","handoff","delete","verified","unregister","forget"]);
  assert.deepEqual(await readdir(state),[]);
  await assert.rejects(readFile(join(home,".cache/rax-tv/tiktok-live")),{code:"ENOENT"});
});

test("a crashed operator can recover once, then separately report a disconnected public room", {timeout:18000}, async t=>{
  const {home,state,options,cli} = await rig(t);
  const worker=spawn(process.execPath,["gpu-once.mjs","--publish",String(Date.now()+300000),"none"],options);
  t.after(()=>worker.kill("SIGKILL"));
  let log="";
  worker.stdout.on("data",s=>{
    log+=s;
    if (log.includes("TikTok public")) worker.kill("SIGKILL");
  });
  const [,signal]=await once(worker,"exit");
  assert.equal(signal,"SIGKILL");
  assert.equal(JSON.parse(await readFile(join(state,"order.json"))).id,123);
  options.env.FIXTURE_IDLE="1";
  assert.equal(JSON.parse((await cli("remote-status")).stdout).phase,"check-cleanup");
  await cli("remote-cleanup");
  await cli("remote-cleanup");
  assert.deepEqual(await readdir(state),["operator.lock"]);
  const events=(await readFile(join(home,"events"),"utf8")).trim().split("\n");
  assert.equal(events.filter(e=>e==="order").length,1);
  assert.deepEqual(events.slice(-4),["delete","verified","unregister","forget"]);
  await assert.rejects(cli("remote-stop"),error=>{
    const state=JSON.parse(error.stdout);
    return error.code===3 && state.phase==="idle" && state.public===true && state.action==="end-in-live-center";
  });
});

test("only installed timed GPU shows use server control and stop reaches the recorded job",async t=>{
  const {home,state,cli}=await rig(t);
  const dir=join(home,".local/share/rax-live-seat/current/toolchain/tv/rax-live");
  await mkdir(dir,{recursive:true});
  await writeFile(join(dir,"server-run"),'#!/bin/bash\nprintf "%s\\n" "$*"\n',{mode:0o700});
  for(const [args,expected] of [
    [["studio-check","--gpu"],"check --gpu"],
    [["studio","--publish","45m","--rent-gpu","--instagram"],"--publish 45m --rent-gpu --instagram"],
    [["server","check","--gpu","--instagram"],"check --gpu --instagram"],
    [["server","status"],"status"],
  ])assert.equal((await cli(...args)).stdout.trim(),expected);
  await assert.rejects(cli("server","worker","--publish","4m","--rent-gpu"));
  await writeFile(join(state,"server-job.json"),"{}");
  for(const action of ["stop","status"]){
    assert.equal((await cli("studio-"+action)).stdout.trim(),action);
    assert.equal((await cli(action)).stdout.trim(),action);
  }
  await assert.rejects(cli("studio","--publish","45m","--rent-gpu"),/server status/);
  await assert.rejects(readFile(join(home,"launch")),{code:"ENOENT"});
});
