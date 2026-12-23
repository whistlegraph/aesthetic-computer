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
import { checkInstagram, instagram as instagramClient } from "./studio-instagram.mjs";

const folder=join(homedir(),".local/state/rax-tv");
const jobFile=join(folder,"server-job.json");
const eventFile=join(folder,"server-event.json");
const pendingFile=join(folder,"youtube-pending.json");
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
  let chat,quota=false;
  // Optional chat and audience requests share the channel's daily quota.
  // Stop those reads on exhaustion. End and recovery use the original API.
  const request=api;
  api=async(...args)=>{
    requireThat(!quota);
    try{return await request(...args);}
    catch(error){if(error.code==="YOUTUBE_QUOTA")quota=true;throw error;}
  };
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

// One instance belongs to one show. Neither remote inputs nor arbitrary
// arguments can change the account, title, local window or broadcast ID.
export function ownInstagram(client,state,{save,signal}) {
  let stage="new",busy=false;
  return async (op,validate)=>{
    requireThat(!busy);
    busy=true;
    try {
      if(op==="ig-end"){
        if(stage==="ended")return;
        stage="closing";
        if(state.id || state.window) await client.end(state);
        stage="ended";
        if(state.id || state.window) await save(null);
        return;
      }
      validate();
      if(op==="ig-create"){
        requireThat(stage==="new");
        stage="creating";
        const input=await client.create(state,()=>save(state),validate);
        requireThat(state.id && state.account);
        validate();
        stage="preview";
        return input;
      }
      if(op==="ig-ready"){
        requireThat(stage==="preview" || stage==="ready");
        const ready=await client.ready(state);
        stage=ready ? "ready" : "preview";
        return ready;
      }
      if(op==="ig-start"){
        requireThat(stage==="ready");
        stage="starting";
        await client.start(state,validate,signal);
        stage="started";
        return;
      }
      requireThat(stage==="started");
      if(op==="ig-sample")return await client.sample(state);
      if(op==="ig-comments")return await client.comments(state);
      throw Error("Unexpected Instagram action");
    } finally {busy=false;}
  };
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
    if(op.startsWith("ig-")){
      requireThat(settings.instagram && settings.seatMode && minutes && arg===undefined && studio);
      const validate=()=>requireThat(active() && phase==="running" && started &&
        ops.now()+10000<until);
      return ops.instagram(op,validate);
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
  const {minutes,instagram,seatMode}=serverArgs(args);
  const brand=await loadBrand(process.env.RAX_TV_INFO,process.env.RAX_TV_TITLE);
  const api=youtubeApi(),halt=new AbortController();
  const {signal}=halt;
  await mkdir(folder,{recursive:true,mode:0o700});
  for(const name of ["server-job","server-event","studio","studio-event","remote-show","order","youtube-pending"])
    requireThat(!await exists(join(folder,name+".json")));
  if(minutes) {
    requireThat(!await publicSession());
    await Promise.all([account(doctl),checkPlan()]);
  }
  let camera,job,released,finished=false,child,recorded=Promise.resolve();
  function record(fields) {
    // TikTok, YouTube and Instagram can all confirm at the same time.
    const update=structuredClone(fields);
    recorded=recorded.then(async()=>{
      const next={...job,...update};
      await writeFile(jobFile+".tmp",JSON.stringify(next),{mode:0o600,flush:true});
      await rename(jobFile+".tmp",jobFile);
      job=next;
    });
    return recorded;
  }
  const ig=seatMode && ownInstagram(await checkInstagram(seatMode,minutes),
    {mode:seatMode,title:brand.title},{save:state=>record({instagram:state}),signal});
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
  const handle=permit({minutes,instagram,seatMode,brand},{
    now:Date.now,signal,channel:()=>availableChannel(api),plan:async()=>{
      await account(doctl);
      return checkPlan();
    },
    reserve:async(studio,until)=>{
      const next={studio,until,title:brand.title,seatMode};
      await writeFile(jobFile,JSON.stringify(next),{flag:"wx",mode:0o600,flush:true});
      job=next;
    },record,instagram:ig,
    rent:async(studio,until)=>{
      camera=remoteSession({studio,deferLaunch:true});
      await camera.acquire({signal,until});
      return camera;
    },
    input:channel=>singleInput(api,channel,brand.title),
    // A timed one-use broadcast can also end on ingest loss if the normal
    // complete transition is unavailable at the rental cutoff.
    create:(channelId,streamId)=>createShow(api,eventFile,{...brand,channelId,streamId,autoStop:true}),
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
      const result=await Promise.allSettled([release(),end(null,false),ig && ig("ig-end")]);
      requireThat(result.every(r=>r.status==="fulfilled"));
      // On an interrupted pipe the local worker still owns recovery.
      if(finished) await unlink(jobFile);
    }
  }
}

// A recovery pipe can end only the recorded room. It cannot rent a
// machine, create an input, open a dashboard for publishing or read chat.
export function recoveryPermit(job,{publicSession,stop,finish,parked}) {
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
      // A parked event stays on this seat. The relay may then finish.
      requireThat(!arg || (validVideo(job.ended) && job.ended===arg) ||
        (validVideo(parked) && parked===arg));
      return;
    }
    // Cleanup closes the local handle before it opens a recovery pipe.
    if(op==="ig-end"){
      requireThat(job.seatMode && !job.instagram && arg===undefined);
      return;
    }
    requireThat(op==="finished");
    opened=false;
    return finish();
  };
}

async function closeRelay(job,parked) {
  let finished=false;
  const handle=recoveryPermit(job,{publicSession,stop:()=>center("stop",job),finish:()=>{finished=true;},parked});
  const child=spawn("ssh",[...ssh,endpoint+"recover "+job.studio],{
    timeout:120000,stdio:["pipe","pipe","inherit"]});
  const [code]=await Promise.all([once(child,"close").then(([code])=>code),
    respond(child.stdout,child.stdin,handle,()=>{})]);
  requireThat(code===0 && finished);
}

// Close one finished show. Effects are injected so the order can be tested.
// An exhausted daily quota is the only YouTube failure that parks an event,
// and only after the rental is verified deleted, Instagram has ended and the
// relay has closed TikTok and removed this show's inputs. Any other failure
// keeps the whole journal for the next attempt.
export async function closeShow(job,ops) {
  requireThat(studioSession(job.studio));
  let event,parked=false;
  const closeYouTube=async()=>{
    event=await ops.event();
    if(!event)return false;
    requireThat(validVideo(event.id) && (!job.ended || event.id===job.ended));
    try {await ops.endYoutube(event);}
    catch(error){
      if(error?.code!=="YOUTUBE_QUOTA")throw error;
      parked=true;
      return false;
    }
    job.ended=event.id;
    return true;
  };
  // Even if one account fails, attempt the others and keep the journal
  // for recovery. Billing cleanup never waits on a video API or browser.
  const closeChannels=async()=>{
    const channels=await Promise.allSettled([closeYouTube(),ops.endInstagram(job)]);
    await ops.saveJob(job);
    if(channels[0].value)await ops.dropEvent();
    await ops.closeRelay(job,parked ? event.id : undefined);
    requireThat(channels.every(x=>x.status==="fulfilled"));
  };
  const result=await Promise.allSettled([ops.recover(job.studio),closeChannels()]);
  requireThat(result.every(x=>x.status==="fulfilled"));
  if(parked){
    await ops.park(event);
    await ops.dropEvent();
  }
  await ops.dropJob();
  return parked;
}

// The same list that rax-tv studio-stop --youtube ends. While it exists no
// show with YouTube can start. A show without YouTube can.
async function pendingRows() {
  if(!await exists(pendingFile))return [];
  const rows=await read(pendingFile);
  requireThat(Array.isArray(rows) && rows.length && rows.every(row=>validVideo(row?.event?.id) &&
    typeof row.published==="boolean"));
  return rows;
}
async function park(event) {
  const rows=await pendingRows();
  if(rows.some(row=>row.event.id===event.id))return;
  await writeFile(pendingFile+".tmp",JSON.stringify([...rows,{event,published:false}]),{mode:0o600,flush:true});
  await rename(pendingFile+".tmp",pendingFile);
}

export async function cleanup() {
  if(!await exists(jobFile))return;
  const job=await read(jobFile);
  const parked=await closeShow(job,{
    event:async()=>await exists(eventFile) ? read(eventFile) : undefined,
    endYoutube:event=>endYoutube({event,published:false},youtubeApi()),
    endInstagram:async job=>{
      if(!job.instagram)return;
      requireThat(["api","producer"].includes(job.seatMode) &&
        job.instagram.mode===job.seatMode && job.instagram.title===job.title);
      const client=await instagramClient(job.seatMode);
      await client.end(job.instagram);
      job.instagram=null;
    },
    saveJob:async job=>{
      await writeFile(jobFile+".tmp",JSON.stringify(job),{mode:0o600,flush:true});
      await rename(jobFile+".tmp",jobFile);
    },
    dropEvent:()=>unlink(eventFile),closeRelay,recover,park,dropJob:()=>unlink(jobFile)});
  if(parked)console.error("YouTube's API quota is used up, so its event is parked. Everything else is closed. "+
    "Run rax-tv studio-stop --youtube after the quota resets at midnight Pacific.");
}

export async function reportStatus(status,event,api) {
  if(!event || !validVideo(event.id) || status.links?.youtube!==videoLink(event.id)) return status;
  try{return {...status,youtube:await showStatus(api,event)};}
  catch(error){
    return {...status,youtube:null,...(error.code==="YOUTUBE_QUOTA" && {youtubeError:"quota-exceeded"})};
  }
}

async function status() {
  const {stdout}=await exec("ssh",[...ssh,endpoint+"status"],{timeout:30000});
  const event=await read(eventFile).catch(e=>{if(e.code!=="ENOENT")throw e;});
  const report=await reportStatus(JSON.parse(stdout),event,youtubeApi());
  if(!report.active && await exists(jobFile))report.recoveryPending=true;
  const waiting=await pendingRows().then(rows=>rows.length,()=>1);
  if(waiting)report.youtubePending=waiting;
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
