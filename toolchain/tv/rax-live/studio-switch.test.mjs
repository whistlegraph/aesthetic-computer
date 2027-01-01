import test from "node:test";
import assert from "node:assert/strict";
import { Readable } from "node:stream";
import { mkdtemp, writeFile, mkdir, rm, copyFile, readFile } from "node:fs/promises";
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { hasLiveGrant, validLogin } from "./studio-instagram.mjs";
import { loadBrand } from "./studio-info.mjs";
import { parseCommand, readRequest, control, validateRequest, instagramRoute, launchIntent } from "./studio-switch.mjs";

const launch={target:"live",action:"on",minutes:45,rentGpu:true};
test("a short login must cover the whole show and cleanup",()=>{
  const cfg={user:"12345",token:"X".repeat(45),expires:3600};
  assert.equal(validLogin(cfg,45,0),true);
  assert.equal(validLogin(cfg,55,0),false);
  assert.equal(validLogin(cfg,0,3600000),false);
  assert.throws(()=>validLogin({...cfg,token:"invalid"},0,0));
  assert.throws(()=>validLogin({...cfg,user:"elsewhere"},0,0));
});
const input=s=>readRequest(Readable.from([s]));
function fixture(){
  const calls=[];
  const ops={
    run:async args=>{
      calls.push(args);
      if(args[0]==="instagram-mode")return "none";
      if(args[0]==="check")return "GPU plan available at $0.76/h. No rental started.";
    },
    center:async()=>"signed in",
    status:async()=>({active:false}),
    worker:async()=>false,
    remote:async()=>false,
    local:async()=>false,
    ads:async args=>{calls.push(args);return {changed:false};}
  };
  return {ops,calls};
}

test("command and JSON transports authorize the same bounded request",async()=>{
  assert.deepEqual(parseCommand(["live","on","45m","--rent-gpu"]),launch);
  assert.deepEqual(await input(JSON.stringify(launch)+"\n"),launch);
  for(const command of ["live on","live on 45m","live on 03m --rent-gpu","live on 4m --rent-gpu now",
      "live on 5m --instagram","live off --apply aaaaaaaaaaaa","ads on --apply abcdef12345;",
      "ads check","ads status --apply aaaaaaaaaaaa","ads status;","ads off 12m --rent-gpu","off","all on"])
    assert.throws(()=>parseCommand(command.split(" ")));
  for(const patch of [{minutes:2},{minutes:121},{minutes:3.5},{minutes:"45"},{rentGpu:false},
    {title:" bad"},{title:"bad\n"},{title:"too".repeat(11)},{title:"$HOME"},{instagram:0},{instagram:"false"},
    {rentGpu:"true"},{account:"other"},{cmd:"id"},{apply:"aaaaaaaaaaaa"},{target:"ads"},{action:"off"}])
    assert.throws(()=>validateRequest({...launch,...patch}));
  for(const invalid of ["null","{}","{","[]",JSON.stringify(launch)+"\n"+JSON.stringify(launch)," ".repeat(1025)])
    await assert.rejects(input(invalid));
});

test("three platforms and one validated title go through the same server without opening Instagram",async()=>{
  const {ops,calls}=fixture();
  const title="raX Midnight Jam";
  const request=parseCommand(["live","on","45m","--rent-gpu","--title",title,"--no-instagram"]);
  assert.deepEqual(request,{...launch,instagram:false,title});
  assert.deepEqual(await input(JSON.stringify(request)),request);
  assert.equal((await loadBrand("",title)).title,title);
  await assert.rejects(loadBrand("","invalid/title"));
  for(const args of [["live","status","--no-instagram"],["live","check","--title"],["live","check","--title","good","--title","two"],
    ["live","check","--no-instagram","--no-instagram"],["live","on","45m","--rent-gpu","--title","../private"]])
    assert.throws(()=>parseCommand(args));
  ops.local=()=>assert.fail();
  ops.run=async(args,reason,env)=>{
    assert.deepEqual(env,{RAX_TV_TITLE:title});
    calls.push(args);
    if(args[0]==="check")return "Twitch Helix verified. Metadata enabled. Saved stream key checked by channel ID.";
  };
  const result=await control(request,ops);
  assert.equal(result.title,title);
  assert.deepEqual(result.channels,{youtube:"live-api",tiktok:"live-center",twitch:"helix+rtmps"});
  assert.deepEqual(calls,[["check","--gpu"],["--publish","45m","--rent-gpu"]]);
});

test("status combines a fresh Helix result, a separate API broadcast and camera health without writing",async()=>{
  const {ops,calls}=fixture();
  const q={target:"live",action:"status"};
  ops.status=async()=>({active:true,twitch:false,viewers:{youtube:3},links:{youtube:"existing"}});
  ops.twitch=async()=>({helix:true,live:true,viewers:0});
  ops.gpu=async()=>({phase:"live",fps:30});
  ops.joined=async()=>({status:"STARTED",viewers:1});
  const result=await control(q,ops);
  assert.equal(result.state,"running");
  assert.deepEqual(result.operator.viewers,{youtube:3,twitch:0,instagram:1});
  assert.equal(result.operator.instagram,"live");
  assert.equal(result.operator.links.youtube,"existing");
  assert.equal(result.operator.twitch,true);
  assert.equal(result.camera.fps,30);
  ops.twitch=ops.gpu=ops.joined=async()=>{throw Error("unavailable")};
  const unavailable=await control(q,ops);
  assert.equal(unavailable.twitch,null);
  assert.equal(unavailable.camera,null);
  assert.equal(unavailable.operator.instagram,undefined);
  assert.deepEqual(calls,[]);
});

test("all four channels are preflighted without ordering or posting",async()=>{
  const {ops,calls}=fixture();
  const check=await control(parseCommand(["live","check"]),ops);
  assert.equal(check.changed,false);
  assert.deepEqual(check.channels,{youtube:"live-api",twitch:"rtmps",tiktok:"live-center",instagram:"live-producer"});
  assert.equal(check.hourlyUSD,0.76);
  assert.deepEqual(calls,[["instagram-mode"],["check","--gpu","--instagram-producer"]]);
  calls.length=0;
  const result=await control(launch,ops);
  assert.equal(result.state,"accepted");
  assert.deepEqual(calls.at(-1),["--publish","45m","--rent-gpu","--instagram-producer"]);
  assert.equal(calls.filter(([cmd])=>cmd==="--publish").length,1);
});

test("a present grant takes priority and a failed check never downgrades or orders",async t=>{
  const vault=await mkdtemp(join(tmpdir(),"ig-config-"));
  t.after(()=>rm(vault,{recursive:true,force:true}));
  await mkdir(join(vault,"whistlegraph"));
  const path=join(vault,"whistlegraph/instagram.env");
  assert.equal(await hasLiveGrant(vault),false);
  await writeFile(path,"WHISTLEGRAPH_IG_TOKEN=for-reels");
  assert.equal(await hasLiveGrant(vault),false);
  await writeFile(path,"WHISTLEGRAPH_IG_LIVE_PAGE_TOKEN=fake");
  assert.equal(await hasLiveGrant(vault),true);
  assert.equal((await instagramRoute("api",()=>assert.fail())).flag,"--instagram");
  await assert.rejects(instagramRoute("error",()=>false));
  const {ops,calls}=fixture();
  ops.local=()=>hasLiveGrant(vault);
  ops.run=async args=>{
    calls.push(args);
    if(args[0]==="instagram-mode")return "none";
    throw Error("no access");
  };
  await assert.rejects(control(launch,ops));
  assert.deepEqual(calls,[["instagram-mode"],["check","--gpu","--instagram-seat"]]);
});

test("unavailable login, pending recovery and another show block a start",async()=>{
  for(const state of [{active:true},{active:false,recoveryPending:true},{active:false,youtubePending:1},
    {active:false,camera:"gpu"},null]){
    const {ops,calls}=fixture();
    ops.status=async()=>state;
    await assert.rejects(control(launch,ops));
    assert.deepEqual(calls,[]);
  }
  const {ops,calls}=fixture();
  ops.center=async()=>"signed out";
  await assert.rejects(control(launch,ops),{reason:"tiktok-signin-needed"});
  assert.deepEqual(calls,[["instagram-mode"]]);
});

test("off never depends on available credentials, publishing or the ad account",async()=>{
  const {ops,calls}=fixture();
  ops.center=ops.ads=ops.local=()=>assert.fail();
  const stop=()=>control(parseCommand(["live","off"]),ops);
  assert.equal((await stop()).state,"off");
  ops.status=async()=>({active:false,recoveryPending:true});
  assert.equal((await stop()).ok,false);
  ops.worker=async()=>true;
  assert.equal((await stop()).ok,false);
  assert.deepEqual(calls,[["stop"],["stop"],["stop"]]);
});

test("paid actions have an independent preview and a rigid apply argument",async()=>{
  const {ops,calls}=fixture();
  ops.run=ops.status=()=>assert.fail();
  for(const args of [["ads","status"],["ads","off"],["ads","on","--apply","aaaaaaaaaaaa"]])
    await control(parseCommand(args),ops);
  assert.deepEqual(calls,[["flip","status"],["flip","off"],["flip","on","--apply","aaaaaaaaaaaa"]]);
  assert.throws(()=>validateRequest({target:"ads",action:"on",apply:"aaaaaaaaaaaa"}));
});

test("off during preflight cancels a delayed launch, including simultaneous starts",async t=>{
  const home=await mkdtemp(join(tmpdir(),"control-stop-"));
  t.after(()=>rm(home,{recursive:true,force:true}));
  const state=join(home,".local/state/rax-tv");
  const cmd=join(home,"server-run");
  await copyFile(join(import.meta.dirname,"server-run"),cmd);
  const fake=(name,body)=>writeFile(join(home,name),"#!/bin/bash\n"+body+"\n",{mode:0o700});
  await fake("systemctl","exit 3");
  await fake("node","exit 0");
  await fake("systemd-run",'echo accepted >>"$HOME/log"');
  const run=(args,id)=>promisify(execFile)("/bin/bash",[cmd,...args],{
    env:{HOME:home,PATH:home+":/usr/bin:/bin",RAX_TV_LAUNCH_ID:id}
  });
  const start=id=>run(["--publish","3m","--rent-gpu","--instagram-producer"],id);
  await launchIntent(state,async id=>{
    await run(["stop"]);
    await assert.rejects(start(id),{code:75});
  });
  await launchIntent(state,first=>launchIntent(state,async second=>{
    await start(first);
    await assert.rejects(start(second),{code:75});
  }));
  assert.equal(await readFile(join(home,"log"),"utf8"),"accepted\n");
});

test("a TikTok-only show uses the timed remote camera and never the three-channel server",async()=>{
  const request=parseCommand(["live","on","30m","--rent-gpu","--tiktok-only"]);
  assert.deepEqual(request,{...launch,minutes:30,only:"tiktok"});
  for(const bad of [{instagram:false},{title:"raX"},{only:"youtube"}])
    assert.throws(()=>validateRequest({...request,...bad}));
  assert.throws(()=>validateRequest({target:"live",action:"off",only:"tiktok"}));
  const {ops,calls}=fixture();
  const tv=[];
  ops.run=async args=>{calls.push(args);assert.fail("server used");};
  ops.center=()=>assert.fail("LIVE Center used");
  ops.tv=async args=>{tv.push(args);return args[0]==="gpu-plan" ? "RTX 4000 at $0.76/h" : "";};
  assert.deepEqual(await control({target:"live",action:"check",only:"tiktok"},ops),
    {target:"live",channels:{tiktok:"live-key"},hourlyUSD:0.76,state:"ready",changed:false});
  assert.deepEqual(await control(request,ops),
    {target:"live",channels:{tiktok:"live-key"},hourlyUSD:0.76,state:"accepted",minutes:30});
  assert.deepEqual(tv,[["gpu-plan"],["check","--rtx"],["gpu-plan"],["check","--rtx"],["remote","--publish","30m"]]);
  // While it runs, status names it, a second start is refused, and off ends it.
  tv.length=0;
  ops.remote=async()=>true;
  ops.run=async args=>{calls.push(args);};
  ops.tv=async args=>{tv.push(args);return args[0]==="remote-status" ? '{"until":"2027-01-01T00:30:00.000Z"}' : "";};
  const running=await control({target:"live",action:"status"},ops);
  assert.equal(running.state,"running");
  assert.equal(running.only,"tiktok");
  assert.equal(running.remote.until,"2027-01-01T00:30:00.000Z");
  await assert.rejects(control(request,ops),{reason:"show-or-recovery-in-progress"});
  await assert.rejects(control({...launch,instagram:false},ops),{reason:"show-or-recovery-in-progress"});
  tv.length=0;
  await control({target:"live",action:"off"},ops);
  assert.deepEqual(tv[0],["remote-stop"]);
  assert.deepEqual(calls.at(-1),["stop"]);
});
