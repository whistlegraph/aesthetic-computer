// Private JSON protocol over the existing authenticated operator connection.
// Every request selects one operation. No shell fragments or provider IDs.
import { execFile } from "node:child_process";
import { randomBytes } from "node:crypto";
import { mkdir, readFile, writeFile, rm } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { promisify } from "node:util";
import { seatLiveGrant, instagram, instagramUrl } from "./studio-instagram.mjs";
import { validTitle } from "./studio-info.mjs";

const usage=[
  "rax-control live check | on 45m --rent-gpu [--no-instagram | --tiktok-only] [--title TITLE]",
  "rax-control live status | off",
  "rax-control ads status | on | off [--apply PREVIEW]",
  "rax-control api    one JSON request on stdin"
].join("\n");
const exec=promisify(execFile);
const bin=join(homedir(),".local/bin");
const validCode=s=>typeof s==="string" && /^[0-9a-f]{12}$/.test(s);
const validMinutes=m=>Number.isInteger(m) && m>=3 && m<=120;
const failure=reason=>{throw Object.assign(Error("Operator request failed"),{reason});};
function requireThat(ok,reason="invalid-request"){if(!ok)failure(reason);}

export function validateRequest(body) {
  requireThat(body && typeof body==="object" && !Array.isArray(body));
  const {target,action}=body;
  const keys=["target","action"];
  const request={target,action};
  requireThat(["live","ads"].includes(target) && ["check","on","off","status"].includes(action));
  if(target==="live" && action==="on"){
    requireThat(validMinutes(body.minutes) && body.rentGpu===true);
    keys.push("minutes","rentGpu");
    Object.assign(request,{minutes:body.minutes,rentGpu:true});
  }
  if(target==="live" && (action==="on" || action==="check")){
    // The one channel with a timed show of its own (rax-tv remote).
    if(Object.hasOwn(body,"only")){
      requireThat(body.only==="tiktok" && !Object.hasOwn(body,"instagram") && !Object.hasOwn(body,"title"));
      keys.push("only");
      request.only="tiktok";
    }
    if(Object.hasOwn(body,"instagram")){
      requireThat(typeof body.instagram==="boolean");
      keys.push("instagram");
      request.instagram=body.instagram;
    }
    if(Object.hasOwn(body,"title")){
      requireThat(validTitle(body.title));
      keys.push("title");
      request.title=body.title;
    }
  } else if(target==="ads"){
    requireThat(action!=="check");
    if(Object.hasOwn(body,"apply")){
      requireThat(action!=="status" && validCode(body.apply) && body.approved===true);
      keys.push("apply","approved");
      request.apply=body.apply;
      request.approved=true;
    }
  }
  requireThat(Object.keys(body).length===keys.length && keys.every(key=>Object.hasOwn(body,key)));
  return request;
}

export function parseCommand(args) {
  const [target,action,value,flag]=args;
  if(args.length===2)return validateRequest({target,action});
  if(target==="live"){
    const body={target,action};
    if(action==="on"){
      requireThat(flag==="--rent-gpu" && /^[1-9][0-9]{0,2}m$/.test(value));
      Object.assign(body,{minutes:Number(value.slice(0,-1)),rentGpu:true});
    }else requireThat(action==="check");
    for(let i=action==="on"?4:2;i<args.length;i++){
      if(args[i]==="--no-instagram" && !Object.hasOwn(body,"instagram"))body.instagram=false;
      else if(args[i]==="--tiktok-only" && !Object.hasOwn(body,"only"))body.only="tiktok";
      else if(args[i]==="--title" && !Object.hasOwn(body,"title"))body.title=args[++i];
      else failure("invalid-request");
    }
    return validateRequest(body);
  }
  requireThat(args.length===4 && target==="ads" && value==="--apply");
  return validateRequest({target,action,apply:flag,approved:true});
}

export async function readRequest(input) {
  let size=0;
  const data=[];
  for await(const chunk of input){
    size+=Buffer.byteLength(chunk);
    requireThat(size<=1024);
    data.push(Buffer.from(chunk));
  }
  let parsed;
  try {parsed=JSON.parse(Buffer.concat(data).toString("utf8"));}
  catch {failure("invalid-request");}
  return validateRequest(parsed);
}

export async function instagramRoute(mode,local) {
  requireThat(["api","none"].includes(mode),"instagram-mode-unavailable");
  if(mode==="api")return {flag:"--instagram",via:"live-api-server"};
  if(await local())return {flag:"--instagram-seat",via:"live-api-seat"};
  return {flag:"--instagram-producer",via:"live-producer"};
}

export function liveState(status,worker){
  requireThat(status && typeof status.active==="boolean","status-unavailable");
  const pending=!!(status.recoveryPending || status.youtubePending || !status.active && status.camera);
  const state=status.active ? "running" : worker ? "starting-or-stopping" : pending ? "recovery-pending" : "off";
  return {target:"live",state,operator:status};
}

// Read providers independently. Failed lookups are unknown, never evidence
// that a broadcast ended or that it is safe to start another rental.
export async function details(result,ops){
  const {operator}=result;
  const [twitch,camera,joined]=await Promise.all([
    ops.twitch().catch(()=>null),
    ops.gpu().catch(()=>null),
    operator.active && !operator.instagram ? ops.joined().catch(()=>null) : null
  ]);
  if(twitch?.helix && operator.active){
    operator.twitch=twitch.live;
    operator.viewers={...operator.viewers,twitch:twitch.viewers};
  }
  if(joined){
    operator.instagram=joined.status==="STARTED" ? "live" : "unconfirmed";
    operator.instagramMode="api";
    if(operator.instagram==="live"){
      operator.links={...operator.links,instagram:instagramUrl};
      operator.viewers={...operator.viewers,instagram:joined.viewers};
    }
  }
  return {...result,twitch,camera};
}

async function joinedInstagram(){
  const read=async name=>JSON.parse(await readFile(join(homedir(),".local/state/rax-tv",name+".json"),"utf8"));
  const extra=await read("instagram-join");
  const job=await read("server-job");
  const state=extra.instagram;
  requireThat(!job.seatMode && !job.instagram && job.studio===extra.studio && job.until===extra.until &&
    job.until>Date.now() && state.title===job.title && state.mode==="api" && state.phase==="live");
  return (await instagram("api")).sample(state);
}

export async function control(request,ops) {
  const q=validateRequest(request);
  if(q.target==="ads"){
    const args=["flip",q.action];
    if(q.apply)args.push("--apply",q.apply);
    return {target:"ads",...await ops.ads(args)};
  }
  // A TikTok-only show runs as its own unit, outside the server's job.
  const status=async()=>{
    const result=liveState(await ops.status(),await ops.worker());
    if(result.state!=="off" || !await ops.remote())return result;
    return {...result,state:"running",only:"tiktok",remote:await ops.tv(["remote-status"],"status-unavailable")
      .then(JSON.parse).catch(()=>null)};
  };
  if(q.action==="status"){
    const result=await status();
    return result.only ? result : details(result,ops);
  }
  if(q.action==="off"){
    if(await ops.remote())await ops.tv(["remote-stop"],"stop-unconfirmed");
    // Local recovery and billing cleanup remain available during a relay outage.
    await ops.run(["stop"],"stop-unconfirmed");
    const result=await status();
    return {...result,ok:result.state==="off"};
  }
  const current=await status();
  requireThat(current.state==="off","show-or-recovery-in-progress");
  if(q.only){
    const plan=await ops.tv(["gpu-plan"],"preflight-failed");
    // The show stages its own relay code. Here only the saved destination and
    // an idle relay are checked.
    await ops.tv(["check"],"preflight-failed");
    const price=/\$([0-9]+(?:\.[0-9]+)?)\/h/.exec(plan);
    const result={target:"live",channels:{tiktok:"live-key"},...(price && {hourlyUSD:Number(price[1])})};
    if(q.action==="check")return {...result,state:"ready",changed:false};
    await ops.tv(["remote","--publish",q.minutes+"m"],"start-unconfirmed");
    return {...result,state:"accepted",minutes:q.minutes};
  }
  const route=q.instagram===false ? null : await instagramRoute(await ops.run(["instagram-mode"],"instagram-mode-unavailable"),
    ()=>ops.local(q.minutes ?? 0));
  const flags=route ? [route.flag] : [];
  const channels={youtube:"live-api",twitch:"rtmps",tiktok:"live-center",...(route && {instagram:route.via})};
  requireThat(await ops.center()==="signed in","tiktok-signin-needed");
  const env=q.title ? {RAX_TV_TITLE:q.title} : {};
  const check=await ops.run(["check","--gpu",...flags],"preflight-failed",env);
  if(check.includes("Twitch Helix verified. Metadata enabled."))channels.twitch="helix+rtmps";
  const price=/GPU plan available at \$([0-9]+(?:\.[0-9]+)?)\/h/.exec(check);
  const result={target:"live",channels,...(q.title && {title:q.title}),...(price && {hourlyUSD:Number(price[1])})};
  if(q.action==="check")return {...result,state:"ready",changed:false};
  // A successful systemd start is only acceptance. The public confirmations
  // for this exact show are read back independently via status.
  await ops.run(["--publish",q.minutes+"m","--rent-gpu",...flags],"start-unconfirmed",env);
  return {...result,state:"accepted",minutes:q.minutes};
}

async function execute(file,args,timeout,reason,env=process.env){
  try {
    const {stdout,stderr}=await exec(file,args,{cwd:import.meta.dirname,timeout,maxBuffer:256*1024,env});
    return (reason==="preflight-failed" ? stdout+"\n"+stderr : stdout || stderr).trim();
  } catch(error){
    if(reason==="start-unconfirmed" && error.code===75)failure("start-cancelled");
    if(reason==="preflight-failed" && /Instagram|Whistlegraph preset/.test(error.stderr||""))
      failure("instagram-preflight-failed");
    failure(reason);
  }
}
const run=(args,reason,env)=>execute("./rax-tv",["server",...args],args[0]==="stop"?660000:145000,
  reason,{...process.env,...env});
const unit=async name=>{
  const state=await execute("systemctl",["--user","show",name,"--property=ActiveState","--value"],8000,"seat-unavailable");
  requireThat(["active","activating","deactivating","inactive","failed","reloading"].includes(state),"seat-unavailable");
  return !["inactive","failed"].includes(state);
};
const ops={
  run,local:seatLiveGrant,
  tv:(args,reason)=>execute("./rax-tv",args,args[0]==="remote-stop"?660000:145000,reason),
  remote:()=>unit("rax-tv-remote.service"),
  joined:joinedInstagram,
  twitch:async()=>JSON.parse(await run(["twitch-status"],"twitch-unavailable")),
  gpu:async()=>JSON.parse(await execute(process.execPath,["gpu-once.mjs","status"],35000,"camera-unavailable")),
  center:()=>execute("./rax-tv",["tiktok-check"],75000,"tiktok-check-failed"),
  status:async()=>JSON.parse(await run(["status"],"status-unavailable")),
  worker:()=>unit("rax-tv-server-seat.service"),
  ads:async args=>{
    const text=await execute(join(bin,"rax-ads"),args,220000,
      args.includes("--apply") ? "ad-change-unconfirmed-check-status" : "ads-unavailable");
    return JSON.parse(text);
  }
};

// The preflight can take a minute. An off request during that time must
// cancel the pending launch even when systemd has no worker to stop yet.
export async function launchIntent(folder,task){
  const id=randomBytes(12).toString("hex");
  const path=join(folder,"start-"+id+".pending");
  await mkdir(folder,{recursive:true,mode:0o700});
  await writeFile(path,"",{flag:"wx",mode:0o600});
  try {return await task(id);}
  finally {await rm(path,{force:true});}
}

async function operate(request) {
  if(request.target!=="live" || request.action!=="on")return control(request,ops);
  return launchIntent(join(homedir(),".local/state/rax-tv"),id=>control(request,{
    ...ops,run:(args,reason,env)=>run(args,reason,{...env,RAX_TV_LAUNCH_ID:id})
  }));
}

// Tailscale verifies the destination host key. No request fields enter argv.
export async function forward(request){
  const body=JSON.stringify(validateRequest(request))+"\n";
  const seat=(await readFile(join(import.meta.dirname,"../../../control-seat"),"utf8")).trim();
  requireThat(/^[a-z_][a-z0-9_-]{0,31}@[a-z0-9][a-z0-9-]{0,62}$/.test(seat),"seat-unavailable");
  const call=exec("tailscale",["ssh",seat,"exec ~/.local/bin/rax-control api"],
    {timeout:720000,maxBuffer:256*1024});
  call.child.stdin.on("error",()=>{});
  call.child.stdin.end(body);
  try {
    const {stdout}=await call.catch(error=>{
      if(error.code===2 && error.stdout)return {stdout:error.stdout};
      throw error;
    });
    const result=JSON.parse(stdout);
    requireThat(result && typeof result.ok==="boolean","seat-unavailable");
    return result;
  } catch {failure("seat-connection-lost-check-status");}
}

if(import.meta.main){
  process.umask(0o077);
  const [side,...args]=process.argv.slice(2);
  if(!args.length || args[0]==="--help")console.log(usage);
  else {
    let result;
    try {
      requireThat(["seat","server"].includes(side));
      const request=args.length===1 && args[0]==="api" ? await readRequest(process.stdin) : parseCommand(args);
      result=side==="server" ? await forward(request) : {ok:true,...await operate(request)};
    } catch(error){ result={ok:false,error:error.reason||"request-failed-check-status"}; }
    console.log(JSON.stringify(result));
    if(!result.ok)process.exitCode=2;
  }
}
