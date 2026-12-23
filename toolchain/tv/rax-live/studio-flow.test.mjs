import test from "node:test";
import assert from "node:assert/strict";
import { execFile } from "node:child_process";
import { promisify } from "node:util";
import { tmpdir } from "node:os";
import { mkdtemp, rm, mkdir, readFile, writeFile, copyFile, readdir } from "node:fs/promises";
import { join } from "node:path";
import { parseBrand } from "./studio-info.mjs";
import { picture } from "./studio-picture.mjs";
import { studioSession } from "./studio.mjs";
import { retireUpcoming } from "./studio-youtube.mjs";
import { monitors, openWall, wallVideo } from "./studio-wall.mjs";
import { placements, serviceAt, videoIn, destinations } from "./wall/layout.mjs";
const run=promisify(execFile);
const display="Monitors: 2\n 0: +*DP-1 2560/700x1440/390+0+1440  DP-1\n 1: +DP-2 2560/600x1440/340+0+0  DP-2";
const brand={title:"raX origin bowl",description:"Into the Bowl.",tags:["Art","Game"],hashtags:["Game"]};

test("studio settings accept one public title and descriptive tags",()=>{
  assert.deepEqual(parseBrand(brand),{title:brand.title,description:"Into the Bowl.\n\n#Game",tags:brand.tags});
  for (const invalid of [{title:"--user"}, {title:"raX\nEnter"}, {tags:["One","one"]},
    {hashtags:["!tag"]},{tags:[]},{title:"\n"},{description:"<script>"}])
    assert.throws(()=>parseBrand({...brand,...invalid}));
  for(const invalid of [[],null,["a".repeat(20)],"a".repeat(19)]) assert.throws(()=>studioSession(invalid));
});

test("profile changes require an explicit service, a checked file and the correct channel",async()=>{
  const calls=[],image="/tmp/portrait.png",yt="UC"+"a".repeat(22);
  const invoke=async (cmd,args)=>{
    assert.equal(cmd,"python3");
    assert.deepEqual(args.slice(0,2),["-B","studio_profile.py"]);
    calls.push(args.slice(2));
    return {stdout:"OK"};
  };
  const channel=async()=>yt;
  for(const args of [[],["--set",image],["--set","unknown",image],["--check","../image.png"]])
    await assert.rejects(picture(args,{invoke,channel}));
  assert.deepEqual(calls,[]);
  await picture(["--check",image],{invoke,channel});
  assert.deepEqual(calls.splice(0),[["check",image]]);
  await assert.rejects(picture(["--set","all",image],{invoke,channel:async()=>"wrong"}));
  assert.deepEqual(calls.splice(0),[["check",image]]);
  await picture(["--set","all",image],{invoke,channel});
  assert.deepEqual(calls,[["check",image],["set",image,"youtube",yt],
    ["set",image,"twitch","-"],["set",image,"tiktok","-"]]);
});

test("one marked signed-in window per service on the upper display",async()=>{
  const calls=[];
  await openWall("testvideo01",async (command,args)=>{
    if (command==="xrandr") return {stdout:display};
    assert.equal(command,join(import.meta.dirname,"studio-chrome"));
    assert.deepEqual(args.map(x=>x.split("=")[0]),["--window-position","--window-size","--app"]);
    calls.push(args);
  });
  const urls=calls.map(a=>a.at(-1).slice(6));
  assert.deepEqual(urls,destinations("testvideo01"));
  assert.deepEqual(urls.map(serviceAt),["YouTube","Twitch","TikTok"]);
  assert.equal(videoIn(urls[0]),"testvideo01");
  assert.deepEqual(calls.map(c=>c[0]),["--window-position=6,40","--window-position=857,40","--window-position=1708,40"]);
  const negative=placements(monitors(display.replace("+0+0","-10-1440")));
  assert.ok(negative.every(b=>b.top<0 && b.left+b.width<2550));
  assert.equal(placements([]).length,3);
  assert.throws(()=>destinations("../invalid"));
  for(const bad of ["https://www.twitch.tv/whistlegraph/test","https://www.twitch.tv/whistlegraph2",
       "https://www.tiktok.com/@whistlegraph/followers","https://www.youtube.com/watch?v=bad",
       "https://www.youtube.com.example/watch?v=testvideo01"])assert.equal(serviceAt(bad),undefined);
});

test("a failed start can hide only its own untouched upcoming event",async()=>{
  const event={id:"testvideo01",streamId:"stream",channelId:"owner",title:"raX"};
  const b={id:event.id,status:{privacyStatus:"public",lifeCycleStatus:"ready"},
    snippet:{channelId:"owner",title:"raX"},contentDetails:{boundStreamId:"stream",enableAutoStart:false}};
  let changes=0;
  const api=async (resource,query,method,body)=>{
    if(!method) return {items:[b]};
    assert.equal(method,"PUT");
    assert.deepEqual(body,{id:event.id,status:{privacyStatus:"private"}});
    ++changes;
    return body;
  };
  for(const [field,key,value] of [["snippet","title","Other"],["snippet","channelId","other"],
    ["snippet","actualStartTime","2026"],["contentDetails","boundStreamId","other"],
    ["contentDetails","enableAutoStart",true],["status","lifeCycleStatus","live"]]){
    const old=b[field][key];
    b[field][key]=value;
    assert.equal(await retireUpcoming(api,event),false);
    b[field][key]=old;
  }
  assert.equal(changes,0);
  assert.ok(await retireUpcoming(api,event));
  assert.equal(changes,1);
});

// Use a temporary HOME, a private executable path containing only fakes, a
// fake network transport, and no real camera or chat module. A typo cannot
// reach a dashboard, SSH host, billing service or streaming provider.
const provider = `
import {createHash} from "node:crypto";
import {appendFileSync,existsSync} from "node:fs";
const record=line=>appendFileSync("calls",line+"\\n");
if (process.env.FAIL==="vps") {
  const end=setInterval(()=>{
    if (existsSync("started")) {
      clearInterval(end);
      setTimeout(()=>process.kill(process.pid,"SIGTERM"),400);
    }
  },30).unref();
}
const id="testvideo01", channelId="operator", streamId="camera";
let phase=process.env.RECOVER ? (process.env.RECOVER==="live" ? "live" : "complete") : "ready", privacyStatus="public",
    bound=process.env.RECOVER ? streamId : undefined;
function broadcast(){return {id,snippet:{title:"raX origin bowl",channelId},status:{lifeCycleStatus:phase,privacyStatus},
 contentDetails:{boundStreamId:bound,enableAutoStart:false,enableAutoStop:!!process.env.SCENE}};}
let igStatus=process.env.SCENE && process.env.RECOVER ? "STARTED" : undefined, polls=0;
globalThis.fetch=async (url,options)=>{
 if(process.env.RAX_TV_SKIP==="youtube"){record("unwanted-youtube");throw Error("Unexpected request");}
 const u=new URL(url),resource=u.pathname.split("/").pop(),p=u.searchParams;
 const ok=data=>({ok:true,json:async()=>data});
 if(u.hostname==="graph.facebook.com" && process.env.FAIL==="gpu-instagram"){
   if(process.env.SCENE?.startsWith("seat-") && process.env.HOME!==process.env.TEST_ROOT+"/seat")
     throw Error("Instagram grant must stay on the seat");
   if(options.headers.Authorization!=="Bearer fake-grant")throw Error("Unexpected grant");
   const row={id:"90001",live_status:igStatus,live_title:"raX origin bowl",
     live_url:"https://www.instagram.com/whistlegraph/live/",current_live_viewer_count:5,
     ingest_state:"RECEIVING",ingest_is_ready_to_start:true,ingest_video_width:720,
     ingest_video_height:1280,ingest_last_heartbeat_time:Math.floor(Date.now()/1000)};
   if(resource==="me")return ok({instagram_business_account:{id:"70001"}});
   if(resource==="70001")return ok({id:"70001",username:"whistlegraph",followers_count:2000});
   if(resource==="live_media"){
     if(options.method==="GET")return ok({data:igStatus?[row]:[]});
     if(igStatus || options.body.get("title")!==row.live_title)throw Error("Wrong preview");
     igStatus="PREVIEW";record("ig-preview");
     return ok({id:row.id,status:"preview",ingest_url:"rtmps://live-upload.instagram.com:443/rtmp/",
       ingest_key:"90001.sample"});
   }
   if(resource===row.id){
     if(options.method==="GET")return ok(row);
     const action=options.body.get("status");
     igStatus=action==="started"?"STARTED":"STOPPED";record("ig-"+action);
     return ok({success:true});
   }
   if(resource==="comments" && options.method==="GET" && igStatus==="STARTED")
     return ok({data:polls++?[{id:"60001",username:"ink",text:"test-guest",timestamp:new Date().toISOString()}]:[]});
   throw Error("Unexpected Instagram request");
 }
 switch(resource) {
  case "token":return ok({access_token:"test",expires_in:300});
  case "channels":return ok({items:[{id:channelId,snippet:{customUrl:"@whistlegraph"}}]});
  case "liveStreams":
    if(options.method==="POST"){
      const stream=JSON.parse(options.body);
      if((process.env.FAIL!=="gpu-once" && !process.env.SCENE) || stream.contentDetails.isReusable!==false || stream.cdn.frameRate!=="30fps")
        throw Error("Wrong input");
      record("input");
      return ok({id:streamId,snippet:{channelId},status:{streamStatus:"created"},
        contentDetails:{isReusable:false},cdn:{ingestionInfo:{
          streamName:"one-time-only",rtmpsIngestionAddress:"rtmps://a.rtmps.youtube.com/live2"}}});
    }
    if(process.env.FAIL==="gpu-once" && !p.has("id")) throw Error("Unexpected saved input");
    return ok({items:[{id:streamId,snippet:{title:"raX"},status:{
    streamStatus:p.has("id")?"active":"inactive",healthStatus:{status:"good"}},
    cdn:{ingestionInfo:{streamName:"test"}},contentDetails:{isReusable:true}}]});
  case "liveBroadcasts":
   if(options.method==="POST"){
    if(JSON.parse(options.body).snippet.title!=="raX origin bowl") throw Error("Title missing");
    const details=JSON.parse(options.body).contentDetails;
    if(details.enableAutoStart!==false || details.enableAutoStop!==!!process.env.SCENE) throw Error("Unexpected lifecycle");
    record("create");return ok(broadcast());
   }
   if(options.method==="PUT"){record("privatize");privacyStatus="private";return ok(broadcast());}
   return ok({items:p.has("id") ? [broadcast()] : []});
  case "bind":
   if(process.env.FAIL==="bind") throw Error("Private provider failure");
   bound=p.get("streamId");record("bind");return ok(broadcast());
  case "transition":
   if(process.env.FAIL==="gpu-quota" && p.get("broadcastStatus")==="complete"){
    phase="live";record("quota");throw Error("Private provider failure");
   }
   phase=p.get("broadcastStatus");record("youtube-"+phase);return ok(broadcast());
  default:throw Error("Unexpected request");
 }
};
`;

const fakeCommand = `
const fs=require("node:fs"),{basename}=require("node:path"),{createHash}=require("node:crypto");
const args=process.argv.slice(2),record=line=>fs.appendFileSync("calls",line+"\\n");
switch(basename(process.argv[1])) {
 case "tar":process.stdout.write("fake archive");break;
 case "ssh":{
  const command=args.at(-1);
  if(command.includes("hashlib"))console.log(createHash("sha256").update("test").digest("hex"));
  if(command.includes("cat >youtube.json")){
    if(command.includes("one-time-only") || !command.includes("rm no-youtube") || !command.includes("umask 077") ||
      JSON.parse(fs.readFileSync(0,"utf8"))[1]!=="one-time-only") process.exit(8);
    fs.unlinkSync("no-youtube");record("key-installed");
  }
  if(command.includes("studio.py check")){
    // The real relay drops YouTube only when its marker is in the directory.
    const marked=command.includes("touch saved-inputs no-youtube") || fs.existsSync("no-youtube");
    console.log(process.env.FAIL.endsWith("-missing") ? "Studio ready: youtube, tiktok" :
      marked ? "Studio ready: twitch, tiktok" : "Studio ready: youtube, twitch, tiktok");
  }
  if(command.includes("cat health")){
    const row={video:9,audio:6,age:.09,width:720,height:1280};
    const wide=/^(vps|gpu)/.test(process.env.FAIL) ? {...row,width:1280,height:720} : row;
    console.log(JSON.stringify({at:Date.now(),youtube:wide,twitch:wide,tiktok:row,instagram:row}));
  }
  const target=command.match(/touch ([a-z.-]+)/);
  if(target)record("relay-"+target[1]);
  if(command.includes("touch no-youtube"))fs.writeFileSync("no-youtube","1");
  if(command.includes("rm -rf --"))fs.rmSync("no-youtube",{force:true});
  if(process.env.FAIL.startsWith("vps")){
   if(/npm install|playwright|chrome/.test(command))record("unwanted-browser");
   if(command.includes("systemd-run --user")){
    if(!command.includes("station.mjs studio") || !command.includes("studio.py live --dual") ||
       !command.includes("RuntimeMaxSec=") || !command.includes("UMask=0077"))process.exit(9);
    record("vps-start");
    if(process.env.FAIL==="vps-interrupt")process.kill(process.ppid,"SIGTERM");
    else if(process.env.FAIL==="vps-offline")fs.writeFileSync("unconfirmed","1");
   }
   if(command.includes("touch twitch.go"))fs.writeFileSync("started","1");
   if(command.includes("systemctl --user stop rax-studio-"))record("vps-stop");
  }
  // Only this scenario lets TikTok publish a saved input unprompted. A
  // stopped feed never closes the room. That takes the LIVE Center button.
  if(process.env.FAIL==="saved-auto" && command.includes("touch tiktok.go"))fs.writeFileSync("live","1");
  if(command.includes("rm -f twitch.json"))record("keys-cleared");
  if(command.includes("rm -rf --"))record("session-removed");
  break;
 }
 case "systemd-run":
  if(!args.includes("--property=ExitType=cgroup") || !args.includes("--service-type=exec") ||
     !args.some(arg=>arg.endsWith("/google-chrome")) || !args.at(-1).endsWith("#rax-wall"))process.exit(9);
  record("viewer");break;
 case "xrandr":break;
 case "python3":{
  const action=args[2], brand=JSON.parse(process.env.RAX_TV_DASHBOARD);
  if(brand.title!=="raX origin bowl")process.exit(3);
  if(action!=="status" && !/^[a-f0-9]{20}$/.test(args[3]))process.exit(4);
  record(action);
  if(action==="prepare" && process.env.FAIL==="draft")process.exit(5);
  if(action==="twitch-live")console.log("live");
  if(action==="publish"){
    if(process.env.FAIL==="saved-stuck")process.exit(5);
    fs.writeFileSync("live","1");
    if(process.env.FAIL==="after-click")process.exit(6);
  }
  if(action==="status" && fs.existsSync("live"))console.log("LIVE");
  if(action==="stop")fs.rmSync("live",{force:true});
  break;
 }
 default:process.exit(7);
}
`;
for(const failure of ["none","draft","bind","after-click","saved","saved-auto","saved-stuck","vps","vps-missing","vps-interrupt","vps-offline",
  "gpu","gpu-once","gpu-instagram","gpu-manual","gpu-missing","gpu-startup","gpu-cleanup","gpu-skip","saved-skip","vps-skip","gpu-quota"])test("isolated operator cycle — "+failure,async t=>{
  const root=await mkdtemp(join(tmpdir(),"studio-dry-"));
  t.after(()=>rm(root,{recursive:true,force:true}));
  const save=(file,text,mode=0o600)=>writeFile(join(root,file),text,{mode});
  await mkdir(join(root,"bin"));await mkdir(join(root,"wall"));
  for(const file of ["studio-control.mjs","studio-vps.mjs","studio-wall.mjs","studio-picture.mjs","studio-info.json","studio-info.mjs","studio-youtube.mjs","studio.mjs","wall/layout.mjs"])
    await copyFile(join(import.meta.dirname,file),join(root,file));
  await copyFile(join(import.meta.dirname,"studio-chrome"),join(root,"studio-chrome"));
  if(failure==="gpu-instagram"){
    for(const file of ["studio-instagram.mjs","studio-instagram-chat.mjs"])
      await copyFile(join(import.meta.dirname,file),join(root,file));
    await mkdir(join(root,"whistlegraph"));
    await save("whistlegraph/instagram.env","WHISTLEGRAPH_IG_LIVE_PAGE_TOKEN=fake-grant");
  }
  for(const name of ["ssh","tar","python3","xrandr","google-chrome","systemd-run"])
    await save("bin/"+name,"#!"+process.execPath+"\n"+fakeCommand,0o700);
  await save("network.mjs",provider);
  await save("input.json",JSON.stringify(brand));
  await save("client.json","{}");await save("whistlegraph-token.json","{}");
  await save("live-status.mjs",`
    import {existsSync,unlinkSync,appendFileSync} from "node:fs";
    export async function publicSession() {
      if(existsSync("unconfirmed")) {
        unlinkSync("unconfirmed");
        appendFileSync("calls","room-offline\\n");
        process.kill(process.pid,"SIGTERM");
      }
      return existsSync("live")?"test-session":null;
    }`);
  await save("studio-audience.mjs",`
    export const audienceState=()=>({read:()=>({youtube:0,twitch:1,tiktok:2}),update:()=>{}});
    export async function studioAudience({show,signal}){
      if (!show.published || (!show.event && show.youtube!==false) || signal.aborted) throw Error("Unpublished show");
      await new Promise(resolve=>signal.addEventListener("abort",resolve,{once:true}));
    }`);
  await save("studio-chat.mjs",`
    import {appendFileSync} from "node:fs";
    export async function studioChat({local,manual,event,instagramEvents}){
      if(manual!==(process.env.FAIL==="gpu-manual")) throw Error("Wrong chat reader");
      if(!event!==(process.env.RAX_TV_SKIP==="youtube")) throw Error("Wrong chat event");
      if(/^(vps|gpu)/.test(process.env.FAIL))appendFileSync("calls",local?"local-chat\\n":"relay-chat\\n");
      if(process.env.FAIL==="gpu-instagram"){
        instagramEvents.once("comment",row=>{
          if(row.source==="instagram" && row.user==="ink" && row.text==="test-guest")
            appendFileSync("calls","ig-chat\\n");
          process.kill(process.pid,"SIGTERM");
        });
        setTimeout(()=>process.kill(process.pid,"SIGTERM"),8500).unref();
      } else setTimeout(()=>process.kill(process.pid,"SIGTERM"),260);
    }`);
  // The headless LIVE Center browser of a saved-input show.
  await save("studio-tiktok.mjs",`
    import {appendFileSync,writeFileSync,rmSync} from "node:fs";
    const action=process.argv[2];
    if(JSON.parse(process.env.RAX_TV_DASHBOARD).title!=="raX origin bowl")process.exit(3);
    appendFileSync("calls",action+"\\n");
    if(action==="publish"){
      if(process.env.FAIL==="saved-stuck")process.exit(5);
      writeFileSync("live","1");
    }
    if(action==="stop")rmSync("live",{force:true});`);
  await save("full-client.mjs",'if(process.env.RAX_TV_GPU!=="0" || /^(vps|gpu)/.test(process.env.FAIL))throw Error();setInterval(()=>{},500);');
  await save("gpu-once.mjs",`
    import {appendFileSync,writeFileSync} from "node:fs";
    function record(event){appendFileSync("calls",event+"\\n");}
    export function remoteSession({studio}){
      if(!/^[a-f0-9]{20}$/.test(studio))throw Error();
      return {
        async acquire({until}){
          if ((process.env.FAIL==="gpu-manual")!==(until==="until-cut")) throw Error("Wrong deadline");
          record("acquire");if(process.env.FAIL==="gpu-startup") throw Error("private key");
        },
        async waitReady(){record("ready");},
        async activate(){record("activate");},
        async release(){record("release");if(process.env.FAIL==="gpu-cleanup")throw Error("private key");}
      };
    }
    export async function recover(id){if(!/^[a-f0-9]{20}$/.test(id))throw Error();record("recover");}`);
  const vps=failure.startsWith("vps"),gpu=failure.startsWith("gpu");
  const flags=vps?["--station"]:gpu?["--rent-gpu"]:failure.startsWith("saved")?["--saved-inputs"]:[];
  const invoke=(args,env={})=>run(process.execPath,["--import","./network.mjs","studio-control.mjs",...args],{
    cwd:root,env:{HOME:root,PATH:join(root,"bin"),RAX_TV_INFO:join(root,"input.json"),RAX_TV_YOUTUBE_DIR:root,
      ...(failure==="gpu-once" && {RAX_TV_YOUTUBE_ONCE:"1"}),
      ...(failure==="gpu-instagram" && {AC_VAULT:root,RAX_TV_INSTAGRAM:"api"}),
      FAIL:failure,INVOCATION_ID:"a".repeat(32),RAX_TV_TIKTOK_WAIT_MS:"1",...env},timeout:15000
  }).then(r=>({...r,code:0}),err=>err);
  const skip=failure.endsWith("-skip");
  const result=await invoke(["--publish",failure==="gpu-manual"?"until-cut":"3m",...flags],skip?{RAX_TV_SKIP:"youtube"}:{});
  const success=["saved","saved-auto","saved-stuck","none","vps","gpu","gpu-once","gpu-instagram","gpu-manual"].includes(failure) || skip;
  assert.equal(result.code,success?0:1);
  assert.doesNotMatch(result.stdout+result.stderr,/Private provider failure|test-session|private key/);
  const log=(await readFile(join(root,"calls"),"utf8")).trim().split("\n");
  const dir=join(root,".local/state/rax-tv");
  if(skip) {
    // Twitch and TikTok alone. No YouTube request, event, link or saved video.
    for(const word of ["unwanted-youtube","create","bind","youtube-live","youtube-complete","relay-youtube.public","privatize"])
      assert.ok(!log.includes(word),word);
    assert.deepEqual(JSON.parse(result.stdout.trim().split("\n").find(line=>line.startsWith("{"))),
      {twitch:"https://www.twitch.tv/whistlegraph",tiktok:"https://www.tiktok.com/@whistlegraph/live"});
    assert.deepEqual(await readdir(dir),[]);
    const order=["relay-saved-inputs","relay-no-youtube","relay-tiktok.go","relay-tiktok.public","relay-twitch.go","relay-stop","keys-cleared","session-removed"];
    assert.deepEqual(log.filter(word=>order.includes(word)),order);
    assert.ok(log.indexOf("publish")<log.indexOf("relay-tiktok.public") && log.includes("stop"));
    if(gpu) assert.deepEqual(log.filter(x=>["acquire","ready","activate","release","relay-chat"].includes(x)),
      ["acquire","ready","activate","relay-chat","release"]);
    if(vps) assert.ok(log.includes("vps-start") && log.includes("vps-stop"));
    // The local dashboards cannot skip it, and nothing else can be skipped.
    for(const [args,env] of [[["--publish","3m"],{RAX_TV_SKIP:"youtube"}],[["--publish","3m",...flags],{RAX_TV_SKIP:"twitch"}]]) {
      const refused=await invoke(args,env);
      assert.equal(refused.code,1);
    }
    assert.deepEqual(await readdir(dir),[]);
    assert.equal((await readFile(join(root,"calls"),"utf8")).trim().split("\n").length,log.length);
    return;
  }
  if(failure==="gpu-once") {
    assert.doesNotMatch(result.stdout+result.stderr,/one-time-only/);
    const steps=["acquire","ready","input","key-installed","create","bind","activate","youtube-live","youtube-complete","keys-cleared"];
    assert.deepEqual(log.filter(s=>steps.includes(s)),steps);
  }
  if(failure==="gpu-quota") {
    // YouTube refuses to end. The rental, TikTok and the relay still close,
    // and only the YouTube event stays behind.
    const pending=join(dir,"youtube-pending.json");
    assert.deepEqual((await readdir(dir)).sort(),["last-video","youtube-pending.json"]);
    assert.deepEqual(JSON.parse(await readFile(pending,"utf8")).map(row=>[row.event.id,row.published]),[["testvideo01",true]]);
    for(const word of ["quota","release","stop","keys-cleared","session-removed"]) assert.ok(log.includes(word),word);
    assert.match(result.stderr,/YouTube did not end/);
    const status=JSON.parse((await invoke(["status"])).stdout);
    assert.deepEqual(status,{active:false,youtubePending:1});
    // A full show waits for that event. A show without YouTube does not.
    const full=await invoke(["--publish","3m","--rent-gpu"],{RECOVER:"live"});
    assert.equal(full.code,1);
    const calls=async()=>(await readFile(join(root,"calls"),"utf8")).trim().split("\n");
    assert.equal((await calls()).filter(word=>word==="create").length,1);
    const other=await invoke(["--publish","3m","--rent-gpu"],{RAX_TV_SKIP:"youtube"});
    assert.equal(other.code,0);
    assert.ok(!(await calls()).includes("unwanted-youtube"));
    assert.equal((await calls()).filter(word=>word==="relay-twitch.go").length,2);
    assert.deepEqual((await readdir(dir)).sort(),["last-video","youtube-pending.json"]);
    // Still refused: the event stays. Once YouTube answers, it ends.
    for(const command of ["youtube-pending","cleanup"]) {
      const again=await invoke([command],{RECOVER:"live"});
      assert.equal(again.code,1);
      assert.ok(await readFile(pending,"utf8"));
    }
    const ended=await invoke(["youtube-pending"],{RECOVER:"live",FAIL:"gpu"});
    assert.equal(ended.code,0);
    assert.match(ended.stdout,/YouTube ended/);
    assert.ok((await calls()).includes("youtube-complete"));
    assert.deepEqual(await readdir(dir),["last-video"]);
    assert.equal((await invoke(["cleanup"])).code,0);
    return;
  }
  if(failure==="gpu-cleanup") {
    assert.deepEqual((await readdir(dir)).sort(),["last-video","studio-event.json","studio.json"]);
    assert.ok(log.includes("release") && log.includes("youtube-complete"));
    assert.ok(!log.includes("session-removed"));
    const other=await invoke(["cleanup-worker"],{RECOVER:"1",INVOCATION_ID:"b".repeat(32)});
    assert.equal(other.code,1);
    assert.doesNotMatch(await readFile(join(root,"calls"),"utf8"),/recover|session-removed/);
    const retry=await invoke(["cleanup-worker"],{RECOVER:"1"});
    assert.equal(retry.code,0);
    assert.match(await readFile(join(root,"calls"),"utf8"),/recover[\s\S]*session-removed/);
    assert.deepEqual(await readdir(dir),["last-video"]);
    return;
  }
  if(failure==="gpu-instagram"){
    assert.doesNotMatch(result.stdout+result.stderr,/test-guest|fake-grant|90001[.]sample/);
    const order=["relay-instagram.enabled","acquire","relay-twitch.go","ig-preview","ig-started",
      "ig-chat","ig-ended","relay-instagram.stop","session-removed"];
    assert.deepEqual(log.filter(line=>order.includes(line)),order);
    assert.ok(log.indexOf("relay-instagram.public")>log.indexOf("ig-started"));
  }
  assert.deepEqual(await readdir(dir),success?["last-video"]:[]);
  assert.deepEqual(log.slice(-2),["keys-cleared","session-removed"]);
  if(vps || gpu){
    // An interrupted start may ask LIVE Center whether the room opened.
    for(const word of ["prepare","viewer","twitch-live","unwanted-browser","local-chat"])
      assert.ok(!log.includes(word),word);
    if(failure.endsWith("-missing")){
      assert.match(result.stderr,/Missing relay inputs — twitch/);
      for(const word of ["create","acquire","vps-start","relay-tiktok.go","relay-twitch.go"])
        assert.ok(!log.includes(word),word);
    }else if(failure==="gpu-startup"){
      assert.ok(log.includes("release") && !log.includes("create"));
    }else if(failure==="vps-interrupt" || failure==="vps-offline"){
      if(failure==="vps-offline")assert.ok(log.includes("room-offline"));
      assert.ok(log.includes("vps-stop") && log.includes("privatize"));
      assert.ok(!log.includes("relay-twitch.go") && !log.includes("youtube-live"));
    }else{
      for(const word of ["relay-tiktok.public","youtube-live","relay-twitch.go","youtube-complete","relay-stop"])
        assert.ok(log.includes(word),word);
      // The saved input only reaches the public after LIVE Center confirms it,
      // and the room only closes when LIVE Center ends it.
      assert.ok(log.indexOf("publish")<log.indexOf("relay-tiktok.public"));
      assert.ok(log.includes("stop"));
      assert.ok(log.indexOf("relay-tiktok.public")<log.indexOf("youtube-live"));
      assert.ok(log.indexOf("youtube-live")<log.indexOf("relay-twitch.go"));
      if(vps){
        assert.ok(log.includes("vps-start") && log.includes("vps-stop") && !log.includes("relay-chat"));
      }else{
        assert.deepEqual(log.filter(x=>["acquire","ready","activate","release","relay-chat"].includes(x)),
          ["acquire","ready","activate","relay-chat","release"]);
      }
    }
  }else if(failure==="saved-stuck"){
    // TikTok stays at its preview. The other two channels still go live.
    assert.match(result.stdout,/TikTok is still at its preview/);
    for(const word of ["publish","youtube-live","relay-twitch.go","youtube-complete","relay-stop"]) assert.ok(log.includes(word),word);
    for(const word of ["relay-tiktok.public","privatize","stop"]) assert.ok(!log.includes(word),word);
  }else if(failure.startsWith("saved")){
    for(const word of ["prepare","viewer","twitch-live","status"]) assert.ok(!log.includes(word),word);
    assert.equal(log.includes("publish"),failure==="saved");
    assert.ok(log.includes("stop"));
    assert.ok(!(await readdir(root)).includes("live"));
    for(const word of ["relay-saved-inputs","youtube-live","relay-twitch.go","relay-tiktok.public","youtube-complete","relay-stop"])
      assert.ok(log.includes(word),word);
  }else if(failure==="none"){
    assert.equal(await wallVideo(dir),"testvideo01");
    assert.deepEqual(log.filter(s=>s!=="viewer" && s!=="stop" && s!=="relay-stop"),[
      "prepare","create","bind","relay-tiktok.go","youtube-live","relay-twitch.go",
      "relay-youtube.public","twitch-live","relay-twitch.public","publish","relay-tiktok.public",
      "youtube-complete","keys-cleared","session-removed"]);
    assert.equal(log.filter(s=>s==="viewer").length,3);
    assert.ok(log.includes("stop")&&log.includes("relay-stop"));
  }else if(failure==="after-click"){
    for(const expected of ["publish","status","stop","youtube-complete","relay-stop"])
      assert.ok(log.includes(expected),expected);
    assert.equal(log.includes("viewer"),false);
    assert.ok(!(await readdir(root)).includes("live"));
  }else{
    assert.equal(log.includes("youtube-live"),false);
    assert.equal(log.includes("privatize"),failure==="bind");
  }
});

// Run both ends of the real bidirectional protocol with separate homes.
// The child PATH contains only the fixtures and filesystem utilities.
// No account, browser, cloud executable or live SSH command is available.
for(const scene of ["live","interrupted","wrong-instagram","seat-live","seat-interrupted"])test("server studio over a private pipe — "+scene,async t=>{
  const mode=scene.startsWith("seat-")?"--instagram-seat":"--instagram";
  const root=await mkdtemp(join(tmpdir(),"studio-server-"));
  t.after(()=>rm(root,{recursive:true,force:true}));
  const save=(path,text,mode=0o600)=>writeFile(join(root,path),text,{mode});
  const bin=join(root,"bin"),relay=join(root,"relay"),seat=join(root,"seat");
  const venv="relay/rax-live/toolchain/tv/rax-live/.venv/bin";
  for(const dir of ["bin","seat","relay/.config/rax-live","relay/.local/state/rax-tv",venv,"wall","whistlegraph"])
    await mkdir(join(root,dir),{recursive:true});
  for(const name of ["studio-control","studio-seat","studio-server","studio-twitch","studio-twitch-login","studio-bridge","studio-info","studio",
    "studio-youtube","studio-vps","studio-wall","studio-picture","studio-instagram","studio-instagram-chat","wall/layout"])
    await copyFile(join(import.meta.dirname,name+".mjs"),join(root,name+".mjs"));
  await copyFile(join(import.meta.dirname,"studio-info.json"),join(root,"studio-info.json"));
  await save("client.json","{}");await save("whistlegraph-token.json","{}");
  await save("input.json",JSON.stringify(brand));
  await save("whistlegraph/instagram.env",scene==="wrong-instagram"?"":"WHISTLEGRAPH_IG_LIVE_PAGE_TOKEN=fake-grant");
  await save("network.mjs",provider);
  const script=(name,source)=>save(name,"#!/bin/bash\nset -eu\n"+source,0o700);
  const {symlink}=await import("node:fs/promises");
  for(const name of ["mkdir","mv","cat","touch","rm","true","flock"])
    await symlink("/usr/bin/"+name,join(bin,name));
  await script("bin/ssh",`
    [[ "$HOME" == "$TEST_ROOT/seat" ]]
    for cmd in "$@"; do :; done
    set -- $cmd
    [[ "$1" == "~/.local/bin/rax-tv-server" ]]
    shift
    if [[ "$1" == session ]];then
      shift
      [[ "$*" == "--publish 3m --rent-gpu ${mode}" ]]
    else
      [[ "$1" == recover && "$2" =~ ^[a-f0-9]{20}$ ]]
    fi
    export HOME="$TEST_ROOT/relay" RAX_TV_ON_RELAY=1 RAX_TV_YOUTUBE_ONCE=1
    unset RAX_TV_INFO RAX_TV_YOUTUBE_DIR
    exec "${process.execPath}" --import ./network.mjs studio-server.mjs "$@"`);
  await script("bin/systemctl","exit 3");
  await script("bin/npm","exit 0");
  await script("bin/tar",`
    if [[ "$1" == cf ]];then echo fake;else
      cat >/dev/null
      touch studio-listeners.mjs live-chat.mjs live-voice.mjs
    fi`);
  await script(venv+"/python",`
    if [[ "$2" == relay.py ]];then exit 0;fi
    [[ "$2" == studio.py && "$3" == check && -f saved-inputs ]]
    if [[ -f no-youtube ]];then
      echo 'Studio ready: twitch, tiktok'
    else
      [[ -f youtube.once && -s youtube.json ]]
      echo 'Studio ready: youtube, twitch, tiktok'
    fi`);
  await save("live-status.mjs",`
    import {existsSync} from "node:fs";
    export async function publicSession(){return existsSync("live")?"a".repeat(64):null;}`);
  await save("studio-tiktok.mjs",`
    import {appendFileSync,writeFileSync,rmSync} from "node:fs";
    if(process.env.HOME!==process.env.TEST_ROOT+"/seat")throw Error("No relay browser");
    const action=process.argv[2];
    appendFileSync("calls","center-"+action+"\\n");
    if(action==="publish"){writeFileSync("live","1");console.log("live");}
    else if(action==="stop"){rmSync("live");console.log("ended");}
    else throw Error("Unexpected action");`);
  await save("studio-audience.mjs",`
    export const audienceState=()=>({read:()=>({}),update:()=>{}});
    export async function studioAudience(){}`);
  await save("studio-chat.mjs",`
    import {existsSync,appendFileSync} from "node:fs";
    export function studioChat({id}){
      return new Promise(resolve=>{
        const wait=setInterval(()=>{
          const dir=process.env.HOME+"/.local/state/rax-tv/studio-"+id+"/";
          if(!existsSync(dir+"twitch.go") || !existsSync(dir+"youtube.public") ||
             !existsSync(dir+"tiktok.public") || !existsSync(dir+"instagram.public"))return;
          clearInterval(wait);
          appendFileSync("calls","all-live\\n");
          if(process.env.SCENE.endsWith("interrupted"))process.exit(31);
          process.kill(process.pid,"SIGTERM");
          resolve();
        },20);
      });
    }`);
  await save("gpu-droplet.mjs","export const account=()=>1,doctl=()=>{},checkPlan=()=>0.9;");
  await save("gpu-once.mjs",`
    import {existsSync,appendFileSync,readFileSync,writeFileSync} from "node:fs";
    const record=what=>appendFileSync("calls",what+"\\n");
    export const recover=async id=>record("recovered");
    export function remoteSession({studio,deferLaunch}){
      if(!deferLaunch || process.env.HOME!==process.env.TEST_ROOT+"/seat")throw Error("Unexpected host");
      const dir=process.env.TEST_ROOT+"/relay/.local/state/rax-tv/studio-"+studio+"/";
      return {
        acquire:async()=>{if(!existsSync(dir+"no-youtube"))throw Error();record("rent");},
        waitReady:async()=>{
          if(JSON.parse(readFileSync(dir+"youtube.json"))[1]!=="one-time-only")throw Error();
          record("ready");
        },
        activate:async()=>{
          if(!existsSync(dir+"tiktok.go"))throw Error();
          const wide={video:2,audio:2,age:0,width:1280,height:720};
          const tall={...wide,width:720,height:1280};
          writeFileSync(dir+"health",JSON.stringify({at:Date.now(),youtube:wide,twitch:wide,tiktok:tall,instagram:tall}));
          record("activate");
        },
        release:async()=>record("release")
      };
    }`);
  const invoke=(args,env={})=>run(process.execPath,["--import","./network.mjs","studio-seat.mjs",...args],
    {cwd:root,timeout:13000,env:{HOME:seat,PATH:bin,TEST_ROOT:root,FAIL:"gpu-instagram",SCENE:scene,
      RAX_TV_INFO:join(root,"input.json"),RAX_TV_YOUTUBE_DIR:root,AC_VAULT:root,RAX_TV_TIKTOK_WAIT_MS:"1",...env}})
    .then(r=>({...r,code:0}),error=>error);
  const result=await invoke(["--publish","3m","--rent-gpu",mode]);
  const calls=()=>readFile(join(root,"calls"),"utf8").catch(()=>"");
  assert.doesNotMatch(result.stdout+result.stderr,/fake-grant|one-time-only|90001.sample|a{64}/);
  assert.equal(result.code,scene.endsWith("live")?0:1,result.stderr+" "+await calls());
  if(scene==="wrong-instagram"){
    assert.equal(await calls(),"");
    return;
  }
  let log=await calls();
  assert.match(log,/rent\ninput\ncreate\nbind\nready\nactivate\ncenter-publish\nyoutube-live\nig-preview\nig-started\nall-live/);
  assert.equal(log.split("release\n").length,2);
  assert.match(log,/youtube-complete/);
  if(scene.endsWith("interrupted")){
    const result=await invoke(["cleanup"],{RECOVER:"complete"});
    assert.equal(result.code,0,result.stderr+" "+await calls());
    log=await calls();
    assert.equal(log.split("rent\n").length,2);
    assert.match(log,/recovered/);
  }
  assert.match(log,/center-stop/);
  assert.match(log,/ig-ended/);
  assert.deepEqual(await readdir(join(seat,".local/state/rax-tv")),[]);
  assert.deepEqual(await readdir(join(relay,".local/state/rax-tv")),["last-video"]);
});
