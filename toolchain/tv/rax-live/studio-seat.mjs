// This side keeps the provider account, YouTube refresh token and LIVE
// Center browser. A validated launch permits one bounded rental and event.
import { spawn,execFile } from "node:child_process";
import { promisify } from "node:util";
import { once } from "node:events";
import { homedir } from "node:os";
import { join } from "node:path";
import { readFile,writeFile,mkdir,unlink,access,rename } from "node:fs/promises";
import { loadBrand } from "./studio-info.mjs";
import { studioSession } from "./studio.mjs";
import { endYoutube } from "./studio-control.mjs";
import { availableChannel, myChannel, youtubeApi, singleInput, createShow, transition, showStatus, videoLink } from "./studio-youtube.mjs";
import { checkPlan, account, doctl } from "./gpu-droplet.mjs";
import { remoteSession, recover } from "./gpu-once.mjs";
import { publicSession } from "./live-status.mjs";
import { serverArgs } from "./studio-server.mjs";
import { respond } from "./studio-bridge.mjs";

const folder=join(homedir(),".local/state/rax-tv");
const jobFile=join(folder,"server-job.json");
const eventFile=join(folder,"server-event.json");
const exec=promisify(execFile);
const ssh=["-T","-oBatchMode=yes","-oForwardAgent=no","-oClearAllForwardings=yes",
  "-oConnectTimeout=8","-oServerAliveInterval=4","-oServerAliveCountMax=2","jasellite"];
const endpoint="~/.local/bin/rax-tv-server ";
const validRoom=id=>typeof id==="string" && /^[0-9a-f]{64}$/.test(id);
const validVideo=id=>typeof id==="string" && /^[\w-]{11}$/.test(id);
const exists=file=>access(file).then(()=>true,e=>{if(e.code==="ENOENT")return false;throw e;});
const read=async file=>JSON.parse(await readFile(file,"utf8"));
function requireThat(ok) {if(!ok) throw Error("Operation outside this show");}

// Only reads for the verified event and its public chat. Never accept an
// endpoint, request body, stream binding, account or destination from SSH.
export function eventReads(api,event) {
  let chat;
  return async ({resource,params})=>{
    if(resource==="channels") {
      const id=await myChannel(api);
      requireThat(id===event.channelId);
      return {items:[{id,snippet:{customUrl:"@whistlegraph"}}]};
    }
    if(resource==="liveChat/messages"){
      requireThat(chat && params.liveChatId===chat);
      const pageToken=params.pageToken;
      requireThat(!pageToken || (typeof pageToken==="string" && pageToken.length<=4096));
      return api("liveChat/messages",{part:"id,authorDetails,snippet",liveChatId:chat,
        maxResults:200,...(pageToken && {pageToken})});
    }
    requireThat(params.id===event.id);
    if(resource==="liveBroadcasts") return api("liveBroadcasts",
      {part:"id,snippet,status,contentDetails,statistics",id:event.id});
    requireThat(resource==="videos");
    const v=await api("videos",{part:"snippet,liveStreamingDetails",id:event.id});
    const item=v.items?.[0];
    requireThat(item?.id===event.id && item.snippet?.channelId===event.channelId);
    chat=item.liveStreamingDetails?.activeLiveChatId;
    return v;
  };
}

async function center(task,brand,signal) {
  const {stdout}=await exec(process.execPath,["studio-tiktok.mjs",task],{
    cwd:import.meta.dirname,signal,timeout:task==="publish"?110000:60000,
    env:{...process.env,RAX_TV_DASHBOARD:JSON.stringify({title:brand.title})}});
  requireThat(stdout.trim()===(task==="publish"?"live":"ended"));
}

export function permit(settings,ops) {
  const {minutes}=settings, until=ops.now()+minutes*60000;
  let phase="new",studio,camera,channelId,streamId,event,reads,room;
  let closed=false,started=false,requested=false,ended=false;
  const active=()=>minutes>0 && !closed && !ops.signal.aborted && ops.now()<until;
  const move=(from,to)=>{
    requireThat(active() && phase===from);
    phase=to;
  };
  return async function handle(op,arg) {
    if(op==="setup"){requireThat(phase==="new");phase="setup";return settings;}
    if(op==="channel"){
      requireThat(phase==="setup");phase="checking";
      channelId=await ops.channel();
      phase="checked";
      return channelId;
    }
    if(op==="plan"){requireThat(phase==="checked");return ops.plan();}
    if(op==="reserve"){
      requireThat(studioSession(arg));
      move("checked","reserving");
      await ops.reserve(arg,until);
      studio=arg;
      phase="reserved";
      return;
    }
    if(op==="acquire"){
      requireThat(studio===arg);
      move("reserved","renting");
      camera=await ops.rent(arg,until);
      phase="rented";
      return;
    }
    if(op==="input"){
      move("rented","creating-input");
      const result=await ops.input(channelId);
      streamId=result.streamId;
      phase="input";
      return result;
    }
    if(op==="event"){
      move("input","creating-event");
      event=await ops.create(channelId,streamId);
      reads=ops.reads(event);
      phase="bound";
      return event;
    }
    if(op==="ready"){
      move("bound","waiting");
      await camera.waitReady(ops.signal);
      phase="ready";
      return;
    }
    if(op==="activate"){
      move("ready","activating");
      await camera.activate(ops.signal);
      phase="running";
      return;
    }
    if(op==="read"){requireThat(reads && !closed);return reads(arg);}
    if(op==="room"){
      requireThat(active() && phase==="running" && !room && validRoom(arg));
      requireThat(arg===await ops.publicSession());
      await ops.record({room:arg});
      room=arg;
      return;
    }
    if(op==="center-publish"){
      requireThat(active() && phase==="running" && !requested);
      requested=true;
      requireThat(await ops.publicSession()===null);
      return ops.center("publish",ops.signal);
    }
    if(op==="center-stop"){
      requireThat(phase==="running" && !ended && validRoom(arg));
      requireThat(arg===await ops.publicSession() && (room===arg || (!room && requested)));
      ended=true;
      return ops.center("stop");
    }
    if(op==="live"){
      requireThat(active() && phase==="running" && arg===event?.id);
      const status=await ops.live(event);
      started||=["live","liveStarting"].includes(status);
      return status;
    }
    if(op==="release"){
      requireThat(minutes && phase!=="renting" && phase!=="reserving");
      closed=true;
      return ops.release();
    }
    if(op==="end"){
      requireThat(minutes && (!arg || arg===event?.id));
      closed=true;
      return ops.end(event,started);
    }
    if(op==="finished"){
      requireThat(!minutes || closed);
      return ops.finish();
    }
    throw Error("Unexpected studio action");
  };
}

export async function seat(args) {
  process.umask(0o077);
  const {minutes,instagram}=serverArgs(args);
  const brand=await loadBrand();
  const api=youtubeApi(),halt=new AbortController();
  const {signal}=halt;
  await mkdir(folder,{recursive:true,mode:0o700});
  for(const name of ["server-job","server-event","studio","studio-event","remote-show","order","youtube-pending"])
    requireThat(!await exists(join(folder,name+".json")));
  if(minutes) {
    requireThat(!await publicSession());
    await Promise.all([account(doctl),checkPlan()]);
  }
  let camera,job,released,finished=false,child;
  async function record(fields) {
    const next={...job,...fields};
    await writeFile(jobFile+".tmp",JSON.stringify(next),{mode:0o600,flush:true});
    await rename(jobFile+".tmp",jobFile);
    job=next;
  }
  const release=async()=>{
    if(camera) await (released??=camera.release());
  };
  const end=async(event,published)=>{
    if(!job || !await exists(eventFile))return;
    const stored=await read(eventFile);
    requireThat(!event || stored.id===event.id);
    await endYoutube({event:stored,published},api);
    await record({ended:stored.id});
    await unlink(eventFile);
  };
  const handle=permit({minutes,instagram,brand},{
    now:Date.now,signal,channel:()=>availableChannel(api),plan:async()=>{
      await account(doctl);
      return checkPlan();
    },
    reserve:async(studio,until)=>{
      const next={studio,until,title:brand.title};
      await writeFile(jobFile,JSON.stringify(next),{flag:"wx",mode:0o600,flush:true});
      job=next;
    },record,
    rent:async(studio,until)=>{
      camera=remoteSession({studio,deferLaunch:true});
      await camera.acquire({signal,until});
      return camera;
    },
    input:channel=>singleInput(api,channel,brand.title),
    create:(channelId,streamId)=>createShow(api,eventFile,{...brand,channelId,streamId}),
    reads:event=>eventReads(api,event),publicSession,
    center:(task,signal)=>center(task,brand,signal),
    live:event=>transition(api,event,"live"),release,end,
    finish:()=>{finished=true;}
  });
  const onStop=()=>{halt.abort();child?.kill("SIGTERM");};
  for(const sig of ["SIGTERM","SIGINT","SIGHUP"]) process.once(sig,onStop);
  const timer=setTimeout(onStop,(minutes ? minutes*60+110 : 110)*1000).unref();
  try {
    // Only fixed words and a checked count of minutes enter the command.
    child=spawn("ssh",[...ssh,endpoint+"session "+args.join(" ")],{stdio:["pipe","pipe","inherit"]});
    const [code]=await Promise.all([once(child,"close").then(([code])=>code),
      respond(child.stdout,child.stdin,handle,()=>halt.abort())]);
    requireThat(code===0 && finished);
  } finally {
    clearTimeout(timer);
    halt.abort();
    child?.stdin.end();
    for(const sig of ["SIGTERM","SIGINT","SIGHUP"]) process.off(sig,onStop);
    if (job) {
      const result=await Promise.allSettled([release(),end(null,false)]);
      requireThat(result.every(r=>r.status==="fulfilled"));
      // On an interrupted pipe the local worker still owns recovery.
      if(finished) await unlink(jobFile);
    }
  }
}

// A recovery pipe can end only the recorded room. It cannot rent a
// machine, create an input, open a dashboard for publishing or read chat.
export function recoveryPermit(job,{publicSession,stop,finish}) {
  requireThat(studioSession(job.studio));
  let opened=false,attempted=false;
  return async (op,arg)=>{
    if(op==="recovery" && !opened) {opened=true;return job.studio;}
    requireThat(opened);
    if(op==="center-stop"){
      requireThat(!attempted && validRoom(job.room) && arg===job.room && await publicSession()===arg);
      attempted=true;
      return stop();
    }
    if(op==="end"){
      requireThat(!arg || (validVideo(job.ended) && job.ended===arg));
      return;
    }
    requireThat(op==="finished");
    opened=false;
    return finish();
  };
}

async function closeRelay(job) {
  let finished=false;
  const handle=recoveryPermit(job,{publicSession,stop:()=>center("stop",job),finish:()=>{finished=true;}});
  const child=spawn("ssh",[...ssh,endpoint+"recover "+job.studio],{
    timeout:120000,stdio:["pipe","pipe","inherit"]});
  const [code]=await Promise.all([once(child,"close").then(([code])=>code),
    respond(child.stdout,child.stdin,handle,()=>{})]);
  requireThat(code===0 && finished);
}

export async function cleanup() {
  if(!await exists(jobFile))return;
  const job=await read(jobFile);
  requireThat(studioSession(job.studio));
  // Billing cleanup never waits on a video API or browser.
  const result=await Promise.allSettled([recover(job.studio),(async()=>{
    if(await exists(eventFile)){
      const event=await read(eventFile);
      requireThat(validVideo(event.id) && (!job.ended || event.id===job.ended));
      await endYoutube({event,published:false},youtubeApi());
      job.ended=event.id;
      await writeFile(jobFile+".tmp",JSON.stringify(job),{mode:0o600,flush:true});
      await rename(jobFile+".tmp",jobFile);
      await unlink(eventFile);
    }
    await closeRelay(job);
  })()]);
  requireThat(result.every(x=>x.status==="fulfilled"));
  await unlink(jobFile);
}

export async function reportStatus(status,event,api) {
  if(!event || !validVideo(event.id) || status.links?.youtube!==videoLink(event.id)) return status;
  const youtube=await showStatus(api,event).catch(()=>null);
  return {...status,youtube};
}

async function status() {
  const {stdout}=await exec("ssh",[...ssh,endpoint+"status"],{timeout:30000});
  const event=await read(eventFile).catch(e=>{if(e.code!=="ENOENT")throw e;});
  const report=await reportStatus(JSON.parse(stdout),event,youtubeApi());
  if(!report.active && await exists(jobFile))report.recoveryPending=true;
  console.log(JSON.stringify(report));
}

async function stopServer() {
  if(!await exists(jobFile))return;
  const {studio}=await read(jobFile);
  requireThat(studioSession(studio));
  await exec("ssh",[...ssh,endpoint+"stop "+studio],{timeout:180000});
}

if(import.meta.main){
  try {
    const args=process.argv.slice(2);
    if(args.length===1 && args[0]==="cleanup") await cleanup();
    else if(args.length===1 && args[0]==="status") await status();
    else if(args.length===1 && args[0]==="stop") await stopServer();
    else await seat(args);
  } catch {
    console.error("Server show unavailable. Check the operator journal and server status.");
    process.exitCode=1;
  }
}
