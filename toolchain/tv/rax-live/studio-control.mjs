// Operator for a single show. Never print process output,
// raw API responses, chat data, the stream URL or any channel keys.
import { execFile, spawn } from "node:child_process";
import { promisify } from "node:util";
import { EventEmitter } from "node:events";
import { homedir } from "node:os";
import { join } from "node:path";
import { randomBytes } from "node:crypto";
import { readFile, writeFile, mkdir, rename, unlink, access } from "node:fs/promises";
import { setTimeout as sleep } from "node:timers/promises";
import { studioSession, untilCut } from "./studio.mjs";
import { privateCheck, studioArchive, startVps, stopVps, vpsRequirements } from "./studio-vps.mjs";
import { loadBrand } from "./studio-info.mjs";
import { openWall, rememberVideo } from "./studio-wall.mjs";
import { picture } from "./studio-picture.mjs";
export { streamInfo } from "./studio-info.mjs";
import { publicSession } from "./live-status.mjs";
import { studioChat } from "./studio-chat.mjs";
import { audienceState, studioAudience } from "./studio-audience.mjs";
import { youtubeApi, videoLink, myChannel, availableChannel, singleInput, dedicatedStream, createShow,
  showStatus, transition, retireUpcoming } from "./studio-youtube.mjs";

const folder = join(homedir(),".local/state/rax-tv");
const file = join(folder,"studio.json");
const eventFile = join(folder,"studio-event.json");
// A YouTube event that could not be ended yet. It outlives its show, so the
// other two channels can go out again while YouTube waits.
const pendingFile = join(folder,"youtube-pending.json");
const exec = promisify(execFile);
const exists = path => access(path).then(()=>true,e=>{if(e.code==="ENOENT")return false;throw e;});
const cmd = async (program,args,timeout=12000) => (await exec(program,args,{timeout,maxBuffer:1024*1024})).stdout.trim();
async function desktop(task,show) {
  const {title,tags}=show.brand;
  const probe=["status","twitch-status"].includes(task);
  const startup=["prepare","publish","twitch-live"].includes(task);
  const {stdout}=await exec("python3",["-B","studio_dashboard.py",task,...(probe ? [] : [show.session])],{
    env:{...process.env,RAX_TV_DASHBOARD:JSON.stringify({title,tags})},
    signal:startup ? stop.signal : undefined, timeout:probe ? 4000 : task==="prepare" ? 100000 : 34000});
  return stdout.trim();
}
// A saved-input show has no creator dashboards open. Its two TikTok clicks
// come from a headless browser on the signed-in LIVE Center profile.
async function center(task,show) {
  if (operator) return operator.ask("center-"+task,show.tiktok);
  const {stdout}=await exec(process.execPath,["studio-tiktok.mjs",task],{
    env:{...process.env,RAX_TV_DASHBOARD:JSON.stringify({title:show.brand.title})},
    signal:task==="publish" ? stop.signal : undefined, timeout:task==="publish" ? 110000 : 60000});
  return stdout.trim();
}
const active = name => cmd("systemctl",["--user","is-active",name]).then(v=>v==="active",()=>false);
const remote = async (script,input,timeout=15000) => {
  const shell = "bash -c '" + script.replaceAll("'", "'\\''") + "'";
  const job=process.env.RAX_TV_ON_RELAY==="1"
    ? exec("/bin/bash",["-ec",script],{cwd:homedir(),timeout})
    : exec("ssh",["-T","-oBatchMode=yes","-oForwardAgent=no","-oClearAllForwardings=yes","-oConnectTimeout=8","jasellite",shell],{timeout});
  job.child.stdin.on("error",()=>{});
  job.child.stdin.end(input);
  return (await job).stdout.trim();
};
function directory(id) {
  const entry=studioSession(id);
  if (!entry) throw Error("Missing session");
  return entry.directory;
}
const at = (id,code) => remote("cd "+directory(id)+" && "+code);
const relayHealth = async id=>JSON.parse(await at(id,"cat health"));
const once = process.env.RAX_TV_YOUTUBE_ONCE==="1";
// A server run receives a narrow set of calls over the operator's SSH
// connection. Local runs continue to use their own accounts directly.
let operator, api = youtubeApi();
const stop = new AbortController();
// TikTok can hold a saved input at a ready preview until LIVE Center confirms.
const tiktokWait = ms => Math.min(ms, Number(process.env.RAX_TV_TIKTOK_WAIT_MS) || ms);

export function studioMinutes(value) {
  if (!/^[1-9][0-9]{0,2}m$/.test(value)) throw Error("Expected minutes");
  const minutes=Number(value.slice(0,-1));
  if (minutes<3 || minutes>120) throw Error("Use 3 to 120 minutes");
  return minutes;
}
// The station and the rented GPU both send a landscape and a portrait picture.
const vpsSize = {youtube:"1280x720",twitch:"1280x720",tiktok:"720x1280",instagram:"720x1280"};
const twoViews = mode => mode==="vps" || mode==="gpu";
export function pictureSize(row) {
  if (Number.isSafeInteger(row?.width) && row.width>0 && row.width<=8192 &&
      Number.isSafeInteger(row?.height) && row.height>0 && row.height<=8192)
    return row.width+"x"+row.height;
  return null;
}
export function receiving(health,name,now=Date.now(),mode) {
  const row=health?.[name];
  return !!(Number.isSafeInteger(health?.at) && Math.abs(now-health.at)<5000 &&
    (!twoViews(mode) || pictureSize(row)===vpsSize[name]) &&
    row?.video>0 && row?.audio>0 && Number.isFinite(row?.age) && row.age>=0 && row.age<3);
}
async function loadShow() {
  const show=JSON.parse(await readFile(file,"utf8"));
  directory(show.session);
  const manual=show.manual===true && show.mode==="gpu";
  if (!(Number.isSafeInteger(show.until) || (manual && show.until===null)) || ![undefined,"local","vps","gpu"].includes(show.mode) ||
      (["vps","gpu"].includes(show.mode) && show.saved!==true) ||
      ![undefined,false].includes(show.youtube) || (show.youtube===false && (show.saved!==true || show.event)) ||
      (show.event && !/^[\w-]{11}$/.test(show.event.id))) throw Error("Invalid show");
  return show;
}
// An Instagram preview and a late TikTok confirmation can finish together.
let saving=Promise.resolve();
function save(show) {
  const write=saving.then(async()=>{
    const tmp=file+"."+show.session+".tmp";
    await writeFile(tmp,JSON.stringify(show),{mode:0o600});
    await rename(tmp,file);
  });
  saving=write.catch(()=>{});
  return write;
}
async function waitFor(check,ms,signal=stop.signal) {
  const end=Date.now()+ms;
  while (Date.now()<end && !signal?.aborted) {
    const value=await check().catch(()=>false);
    if (value) return value;
    await sleep(1400);
  }
  throw Error("Timeout");
}
const targets = ["youtube","twitch","tiktok"];
const allTargets = [...targets, "instagram"];
// RAX_TV_SKIP=youtube leaves YouTube out of a saved-input show. Its API quota
// can run out while Twitch and TikTok are fine. The show records the choice.
export function skipsYoutube(value=process.env.RAX_TV_SKIP) {
  if (value===undefined || value==="") return false;
  if (value!=="youtube") throw Error("Only YouTube can be skipped");
  return true;
}
const showTargets = show => show.youtube===false ? targets.slice(1) : targets;
// A single private snapshot per show. Checking status never opens another
// player or requests a second copy of the platform statistics.
const viewerFile=show=>join(folder,"studio-"+show.session+".viewers");
export function currentViewers(row,now=Date.now()) {
  if (!Number.isSafeInteger(row?.at) || row.at>now || now-row.at>=15000 ||
      !row.studio || typeof row.studio!=="object" || Array.isArray(row.studio)) return null;
  const counts={};
  for (const name of allTargets) {
    if (!Object.hasOwn(row.studio,name)) continue;
    const n=row.studio[name];
    counts[name]=Number.isInteger(n) && n>=0 && n<1e9 ? n : null;
  }
  return counts;
}
async function saveViewers(show,studio) {
  const path=viewerFile(show), tmp=path+".tmp";
  await writeFile(tmp,JSON.stringify({at:Date.now(),studio}),{mode:0o600});
  await rename(tmp,path);
}
const links = show=>({...(show.event && {youtube:videoLink(show.event.id)}),twitch:"https://www.twitch.tv/whistlegraph",
  tiktok:"https://www.tiktok.com/@whistlegraph/live",
  ...(show.instagram?.phase==="live" && {instagram:"https://www.instagram.com/whistlegraph/live/"})});
async function parked() {
  if (!await exists(pendingFile)) return [];
  const rows=JSON.parse(await readFile(pendingFile,"utf8"));
  if (!Array.isArray(rows) || !rows.length || rows.some(row=>!/^[\w-]{11}$/.test(row?.event?.id) ||
      typeof row.published!=="boolean")) throw Error("Invalid pending YouTube events");
  return rows;
}
async function savePending(rows) {
  if (!rows.length) return unlink(pendingFile).catch(e=>{if(e.code!=="ENOENT")throw e;});
  const tmp=pendingFile+".tmp";
  await writeFile(tmp,JSON.stringify(rows),{mode:0o600});
  await rename(tmp,pendingFile);
}
async function status() {
  const waiting=(await parked().catch(()=>[null])).length;
  const pending=waiting ? {youtubePending:waiting} : {};
  if (!await exists(file)) return {active:false,...pending};
  const show=await loadShow();
  const [health,youtube,tiktok,twitch] = await Promise.all([
    relayHealth(show.session).catch(()=>null),
    show.event && !show.server ? showStatus(api,show.event).catch(()=>null) : null,
    publicSession().then(s=>s?show.tiktok===s:false,()=>null),
    show.saved ? null : desktop("twitch-status",show).then(s=>s==="live" ? true : s==="offline" ? false : null,()=>null)]);
  const outputs=show.instagram ? allTargets : targets;
  const running=await active(process.env.RAX_TV_ON_RELAY==="1" ? "rax-tv-server" : "rax-tv-studio");
  const viewers=running && show.published ? await readFile(viewerFile(show),"utf8")
    .then(JSON.parse).then(row=>currentViewers(row)).catch(()=>null) : null;
  if (viewers && tiktok===false) delete viewers.tiktok;
  if (viewers && youtube && youtube!=="live") delete viewers.youtube;
  if (viewers && twitch===false) delete viewers.twitch;
  return {active:running,camera:show.mode || "local",until:show.manual ? null : new Date(show.until).toISOString(),
    youtube,tiktok,twitch:twitch ?? (Number.isInteger(viewers?.twitch) ? true : null),
    twitchConfirmedAt:show.twitchConfirmedAt,viewers,
    ...(show.instagram && {instagram:show.instagram.phase,instagramMode:show.instagram.mode}),
    relay:Object.fromEntries(outputs.map(name=>[name,receiving(health,name,Date.now(),show.mode)])),
    resolution:Object.fromEntries(outputs.map(name=>[name,pictureSize(health?.[name])])),
    ...(show.youtube===false && {skipped:["youtube"]}),...pending,
    ...(show.event && {links:links(show)})};
}
// A show without YouTube never asks its API for anything.
async function check(skip=false) {
  const verified={};
  if (operator) verified.channelId=await operator.ask("channel");
  else if (!skip && once) verified.channelId=await availableChannel(api);
  else if (!skip) {
    verified.channelId=await myChannel(api);
    const digest=await remote("python3 -c 'import hashlib,json,pathlib;print(hashlib.sha256(json.loads((pathlib.Path.home()/\".config/rax-live/youtube-whistlegraph-rax.json\").read_text())[1].encode()).hexdigest())'");
    verified.streamId=await dedicatedStream(api,digest);
  }
  if (await publicSession() || await exists(file) || await exists(eventFile) ||
      await exists(join(folder,"order.json")) || await exists(join(folder,"remote-show.json")))
    throw Error("A show is already in progress");
  if (!skip && await exists(pendingFile)) throw Error("An earlier YouTube event is still open");
  await remote("cd ~/rax-live/toolchain/tv/rax-live && .venv/bin/python -B relay.py check && flock -n ~/.config/rax-live true && ! systemctl --user is-active --quiet rax-live rax-tv-follow");
  return verified;
}
function verifyInputs(result,skip=false) {
  const wanted = skip ? targets.slice(1) : targets;
  if (result === "Studio ready: " + wanted.join(", ")) return;
  const listed = result.startsWith("Studio ready: ") ? result.slice(14).split(", ") : [];
  const missing = wanted.filter(name => !listed.includes(name));
  // A marker the relay did not honour must never pass as a shorter show.
  if (!missing.length) console.error("Unexpected relay inputs");
  if (missing.length) console.error("Missing relay inputs — " + missing.join(", "));
  if (missing.includes("twitch")) console.error("Save the key privately with rax-tv studio-key twitch.");
  throw Error("Incomplete outputs");
}
async function prepare(show) {
  const dir=directory(show.session);
  const vps=show.mode==="vps";
  const archive=await studioArchive({vps,readers:!vps});
  await remote("umask 077 && mkdir -p ~/.local/state/rax-tv && mkdir -m 700 "+dir+" && cd "+dir+
    " && tar xf -"+(vps ? " && "+vpsRequirements :
    " && mkdir chat && mv studio-listeners.mjs live-chat.mjs live-voice.mjs chat/"+
    " && cd chat && echo '{}' > package.json && npm install --prefer-offline --no-fund --no-audit --no-save --ignore-scripts playwright-core@1.60.0 >/dev/null"),archive,60000);
  if (show.saved) await at(show.session,"touch saved-inputs");
  else await desktop("prepare",show);
  // Stage without a YouTube destination until rental succeeds. Never
  // fall back to the reusable destination on a single-input show.
  if (show.youtube===false || once) await at(show.session,"touch no-youtube");
  if (show.instagram) await at(show.session,"touch instagram.enabled");
  const ready=await at(show.session,"~/rax-live/toolchain/tv/rax-live/.venv/bin/python -B studio.py check");
  verifyInputs(ready,show.youtube===false || once);
}

async function installInput(show,channelId) {
  const {streamId,input}=operator ? await operator.ask("input") : await singleInput(api,channelId,show.brand.title);
  const result=await remote("set -eCu; umask 077; cd "+directory(show.session)+
    "; test -f no-youtube && test ! -e stop && test ! -e tiktok.go || exit 1"+
    "; cat >youtube.json; touch youtube.once; rm no-youtube"+
    "; ~/rax-live/toolchain/tv/rax-live/.venv/bin/python -B studio.py check",
    JSON.stringify(input));
  verifyInputs(result);
  return streamId;
}

export async function endYoutube(show,client=api) {
  if (operator) return operator.ask("end",show.event?.id);
  if (!show.event) return;
  if (await myChannel(client)!==show.event.channelId) throw Error("Wrong channel");
  if (!show.published && await retireUpcoming(client,show.event)) return;
  let phase=await showStatus(client,show.event);
  if (phase==="liveStarting") {
    phase=await waitFor(async()=>{
      const current=await showStatus(client,show.event);
      return current!=="liveStarting" && current;
    },20000,null);
  }
  if (phase==="complete") return;
  if (phase!=="live") throw Error("Check YouTube");
  await transition(client,show.event,"complete");
  await waitFor(async()=>await showStatus(client,show.event)==="complete",30000,null);
}
// End the events an earlier show had to leave open. Keep the ones that still refuse.
async function endParked() {
  const rows=await parked(), left=[];
  for (const row of rows) await endYoutube(row).catch(()=>left.push(row));
  if (rows.length) await savePending(left);
  if (left.length) throw Error("YouTube pending");
  if (rows.length) console.log("YouTube ended");
}

async function endTikTok(show) {
  if (!show.tiktok) return;
  const session=await publicSession();
  if (!session) return;
  if (session!==show.tiktok) throw Error("Another TikTok show");
  // Stopping the feed leaves the room open for minutes. End it in LIVE Center
  // in every mode. Only a saved-input show may fall back to waiting it out.
  try { await (show.saved ? center("stop",show) : desktop("stop",show)); }
  catch (error) {
    if (!show.saved) throw error;
    console.error("LIVE Center did not end TikTok. End it there or wait for TikTok to close the idle room, then run rax-tv studio-stop.");
  }
  await waitFor(async()=>await publicSession()===null,25000,null);
}

async function finishChannels(show,camera,instagramTask) {
  if (!operator && !show.event && await exists(eventFile)) show.event=JSON.parse(await readFile(eventFile,"utf8"));
  if ((show.event || show.youtube===false) && !show.tiktok && show.requestedTikTok &&
      Date.now()-show.requestedTikTok<45000 &&
      (show.saved || await desktop("status",show).catch(()=>"")==="LIVE"))
    show.tiktok=await publicSession().catch(()=>null);
  await save(show);
  const closeInstagram=async()=>{
    if (!show.instagram) return;
    await instagramTask;
    const {endInstagram}=await import("./studio-instagram.mjs");
    await endInstagram(show,remote,show.instagram.seat ? operator?.instagram : undefined);
  };
  const close=Promise.allSettled([endYoutube(show),endTikTok(show),closeInstagram()]);
  // Let the dashboards end a healthy feed. Bound transmission even if a
  // dashboard changed, an auth grant expired or the network is down.
  await Promise.race([close,sleep(2500,undefined,{ref:false})]);
  if (camera && camera.exitCode===null) camera.kill("SIGTERM");
  await at(show.session,"touch stop").catch(()=>{});
  const [yt,tt,ig]=await close;
  const unknown=show.requestedTikTok && !show.tiktok &&
    await publicSession().then(value=>value!==null,()=>true);
  const localDone=await remote("test ! -e "+directory(show.session)+
    " || (cd "+directory(show.session)+" && rm -f twitch.json tiktok/key.json instagram.tmp instagram.go youtube.json)").then(()=>true,()=>false);
  if (yt.status!=="fulfilled" || tt.status!=="fulfilled" || ig.status!=="fulfilled" || !localDone || unknown) {
    console.error(JSON.stringify({youtube:yt.status,tiktok:tt.status,instagram:ig.status,relaySecretsRemoved:localDone}));
    const error=Error("Cleanup pending");
    error.youtubeOnly=yt.status!=="fulfilled" && tt.status==="fulfilled" && ig.status==="fulfilled" && localDone && !unknown;
    throw error;
  }
}
async function finish(show,camera,gpu,instagramTask) {
  // A failed API call must never keep the rental running. Preserve both
  // journals until the camera and the channels have finished separately.
  const stopCamera=async()=>{
    if (show.mode==="vps") return remote(stopVps(show.session));
    if (show.mode!=="gpu" || (operator && !gpu)) return;
    if (gpu) return gpu.release();
    const {recover}=await import("./gpu-once.mjs");
    return recover(show.session);
  };
  const [source,channels]=await Promise.allSettled([stopCamera(),finishChannels(show,camera,instagramTask)]);
  for (const suffix of ["",".tmp"]) await unlink(viewerFile(show)+suffix).catch(()=>{});
  if (source.status!=="fulfilled") console.error("Camera cleanup pending. Run rax-tv "+(operator?"server stop":"studio-stop")+".");
  // The camera, TikTok and the relay are closed and only YouTube refused.
  // Keep its event alone, so one channel's trouble does not hold the others.
  if (!operator && source.status==="fulfilled" && channels.status==="rejected" && channels.reason?.youtubeOnly && show.event) {
    await savePending([...await parked(),{event:show.event,published:show.published===true}]);
    await removeShow(show);
    console.error("YouTube did not end. Everything else is closed. Run rax-tv studio-stop --youtube to end it.");
    throw Error("YouTube pending");
  }
  if (source.status!=="fulfilled" || channels.status!=="fulfilled") throw Error("Cleanup pending");
  await removeShow(show);
}
async function removeShow(show) {
  const dir=directory(show.session);
  await remote("test ! -e "+dir+" || (test ! -L "+dir+" && rm -rf -- "+dir+")");
  if (!operator && await exists(eventFile)) await unlink(eventFile);
  await unlink(file);
}
async function publish(minutes,profilePath,option) {
  const mode=option==="--station"?"vps":option==="--rent-gpu"?"gpu":"local";
  const saved=mode!=="local" || option==="--saved-inputs";
  const skip=skipsYoutube();
  if (skip && !saved) throw Error("Skipping YouTube needs saved inputs");
  const manual=minutes===untilCut && mode==="gpu";
  const until=manual ? Infinity : Date.now()+minutes*60000;
  const timer=manual ? null : setTimeout(()=>stop.abort(),minutes*60000).unref();
  const halt=()=>stop.abort();
  for (const event of ["SIGINT","SIGTERM","SIGHUP"]) process.once(event,halt);
  const show={mode,saved,...(operator && {server:true}),session:randomBytes(10).toString("hex"),until:manual ? null : until,
    ...(manual && {manual:true}),...(skip && {youtube:false}),brand:operator?.brand ?? await loadBrand(),
    invocation:process.env.INVOCATION_ID};
  let camera,chat,gpu,audience,instagramTask,instagramClient,tiktokPending=false;
  const instagramMode=process.env.RAX_TV_INSTAGRAM;
  if (instagramMode) {
    if (mode!=="gpu" || manual || !["api","producer"].includes(instagramMode))
      throw Error("Instagram needs a timed GPU studio");
    const {checkInstagram}=await import("./studio-instagram.mjs");
    instagramClient=operator?.instagram || await checkInstagram(instagramMode);
    show.instagram={mode:instagramMode,title:show.brand.title,phase:"requested",
      ...(operator?.instagram && {seat:true})};
  }
  const validate=()=>{if(stop.signal.aborted || Date.now()+5000>=until)throw Error("Show ended");};
  const verified=await check(skip);
  validate();
  // Journal the random session on both hosts before opening any input.
  if (operator) await operator.ask("reserve",show.session);
  validate();
  await save(show);
  try {
    if (profilePath) {
      await picture(["--set","all",profilePath],{signal:stop.signal,channel:()=>verified.channelId});
      validate();
    }
    console.log(saved?"Checking saved relay inputs":"Preparing signed-in creator dashboards");
    await prepare(show);
    validate();
    if (mode==="gpu") {
      if (operator) gpu=operator.camera(show.session);
      else {
        const {remoteSession}=await import("./gpu-once.mjs");
        gpu=remoteSession({studio:show.session});
      }
      await gpu.acquire({signal:stop.signal,until:manual ? untilCut : until});
      validate();
    }
    // After its first video packet the relay waits only 15 seconds for
    // go. Let the server bind the event during GPU warmup, before that
    // first packet. A local single-input trial can still wait for ready.
    if (gpu && once && !operator) await gpu.waitReady(stop.signal);
    // YouTube schedules a public event with automatic start disabled.
    if (!skip) {
      if (once) {
        validate();
        verified.streamId=await installInput(show,verified.channelId);
        validate();
      }
      show.event=operator ? await operator.ask("event") : await createShow(api,eventFile,{...show.brand,...verified});
      await save(show);
      validate();
    }
    if (gpu && (!once || operator)) await gpu.waitReady(stop.signal);
    if (saved) {
      if (await publicSession()) throw Error("Another TikTok LIVE is already in progress");
      show.requestedTikTok=Date.now();
      await save(show);
      validate();
    }
    await at(show.session,"touch tiktok.go");
    validate();
    if (mode==="vps") await remote(startVps(show));
    else if (gpu) await gpu.activate(stop.signal);
    else {
      camera=spawn(process.execPath,["full-client.mjs","live"],{stdio:["ignore","inherit","inherit"],
        env:{...process.env,RAX_TV_STUDIO:show.session,RAX_TV_FOLLOW:"0",RAX_TV_GPU:"0",
          RAX_TV_CHAT:"off",RAX_TV_DENSITY:"720",RAX_TV_FPS:"30",RAX_TV_YOUTUBE:"0",
          // The relay only routes two pictures for a saved-input show.
          RAX_TV_WIDE:saved?"1":"0"}});
      camera.once("exit",halt);
      camera.once("error",halt);
    }
    await waitFor(async()=>{
      const h=await relayHealth(show.session);
      return (skip || receiving(h,"youtube",Date.now(),mode)) && receiving(h,"tiktok",Date.now(),mode);
    },70000);
    validate();
    // A saved TikTok key can expire or require manual confirmation.
    // Do not take the other two channels live if that happens.
    if (saved) {
      show.tiktok=await waitFor(publicSession,tiktokWait(8000)).catch(()=>null);
      validate();
      if (!show.tiktok) {
        console.log("TikTok is holding the preview. Confirming Go LIVE in LIVE Center");
        show.requestedTikTok=Date.now();
        await save(show);
        const clicked=await center("publish",show).then(()=>true,()=>false);
        validate();
        show.tiktok=await waitFor(publicSession,tiktokWait(clicked ? 32000 : 40000)).catch(()=>null);
      }
      await save(show);
      // TikTok alone needs a person or a signed-in browser. Never hold the
      // other two channels for it. It can join whenever Go LIVE is pressed.
      if (show.tiktok) {
        if (operator) await operator.ask("room",show.tiktok);
        await at(show.session,"touch tiktok.public");
      }
      else {
        tiktokPending=true;
        console.log("TikTok is still at its preview. Going live on "+(skip ? "Twitch" : "YouTube and Twitch")+". Press Go LIVE in LIVE Center at any time to add TikTok.");
      }
      validate();
    }
    if (!skip) {
      const start=()=>operator ? operator.ask("live",show.event.id) : transition(api,show.event,"live");
      await waitFor(async()=>["live","liveStarting"].includes(await start()),50000);
      validate();
      await waitFor(async()=>await showStatus(api,show.event)==="live",30000);
    }
    show.published=true;
    await save(show);
    validate();
    if (operator?.twitch) {
      await operator.twitch.update(show.brand);
      validate();
    }
    await at(show.session,"touch twitch.go");
    if (!skip) await at(show.session,"touch youtube.public");
    await waitFor(async()=>receiving(await relayHealth(show.session),"twitch",Date.now(),mode),25000);
    if (!saved && await desktop("twitch-live",show).catch(()=>"") === "live") {
      show.twitchConfirmedAt=new Date().toISOString();
      await at(show.session,"touch twitch.public");
    } else if (operator?.twitch && await operator.twitch.sample().catch(()=>null)) {
      show.twitchConfirmedAt=new Date().toISOString();
      await save(show);
      await at(show.session,"touch twitch.public");
    } else console.warn("Twitch received packets. Waiting for public confirmation.");
    validate();
    if (!saved) {
      if (await publicSession()) throw Error("Another TikTok LIVE is already in progress");
      // Leave an intent before asking the browser to publish.
      show.requestedTikTok=Date.now();
      await save(show);
      validate();
      await desktop("publish",show);
      show.tiktok=await waitFor(publicSession,32000);
      await save(show);
      await at(show.session,"touch tiktok.public");
    }
    console.log(JSON.stringify(links(show)));
    if (show.event) await rememberVideo(show.event.id).catch(()=>console.warn("Last video unavailable"));
    if (!saved && process.env.RAX_TV_WALL!=="0" && !stop.signal.aborted)
      void openWall(show.event.id).catch(()=>console.warn("Open the players with rax-tv studio-wall"));
    let chatState="off";
    const instagramEvents=show.instagram && new EventEmitter();
    if (mode!=="vps") chat=studioChat({id:show.session,event:show.event,signal:stop.signal,api,manual,local:mode==="local",instagramEvents,
      onTikTok:state=>{chatState=state;}})
      .catch(()=>{chatState="lost";console.warn("Studio chat unavailable");});
    const counts=audienceState();
    audience=studioAudience({show,api,signal:stop.signal,state:counts,chat:()=>chatState,
      ...(operator?.twitch && {twitch:operator.twitch.sample}),
      onTwitch:show.twitchConfirmedAt ? undefined : async()=>{
        show.twitchConfirmedAt=new Date().toISOString();
        await save(show);
        await at(show.session,"touch twitch.public");
      }})
      .catch(()=>console.warn("Audience unavailable"));
    if (show.instagram) {
      const {runInstagram}=await import("./studio-instagram.mjs");
      instagramTask=runInstagram(show,{client:instagramClient,signal:stop.signal,save,remote,
        receiving:async()=>receiving(await relayHealth(show.session),"instagram",Date.now(),mode),
        audience:sample=>counts.update("instagram",sample),events:instagramEvents})
        .catch(()=>console.warn("Instagram cleanup pending. The primary channels continue."));
    }
    let lastHealthy=Date.now();
    while (!stop.signal.aborted) {
      await sleep(Math.min(6000,Math.max(0,until-Date.now())),null,{signal:stop.signal}).catch(()=>{});
      if (Date.now()>=until) stop.abort();
      if (!stop.signal.aborted) await saveViewers(show,counts.read()).catch(()=>{});
      if (tiktokPending && !stop.signal.aborted) {
        const session=await publicSession().catch(()=>null);
        if (session) {
          tiktokPending=false;
          show.tiktok=session;
          await save(show);
          if (operator) await operator.ask("room",session);
          await at(show.session,"touch tiktok.public");
          console.log("TikTok joined the show");
        }
      }
      if (mode!=="local" && !stop.signal.aborted) {
        const health=await relayHealth(show.session).catch(()=>null);
        if (showTargets(show).every(name=>receiving(health,name,Date.now(),mode))) lastHealthy=Date.now();
        else if (Date.now()-lastHealthy>30000) throw Error("Simulcast feed lost");
      }
    }
  } finally {
    stop.abort();
    clearTimeout(timer);
    try {await finish(show,camera,gpu,instagramTask);}
    finally {await Promise.all([chat,audience]);}
  }
}
export async function main(args,seat) {
  if (seat) {
    if (!once || process.env.RAX_TV_ON_RELAY!=="1" || skipsYoutube())
      throw Error("Expected a server session");
    operator=seat;
    api=seat.read;
    seat.signal.addEventListener("abort",()=>stop.abort(),{once:true});
  }
  process.umask(0o077);
  await mkdir(folder,{recursive:true,mode:0o700});
  if (args.length===1 && args[0]==="status") console.log(JSON.stringify(await status()));
  else if (args.length===1 && args[0]==="rehearse") {
    const result=await privateCheck(remote,{rehearsal:true});
    if (!/^Private VPS check passed\. [a-z0-9 .,:]+$/i.test(result)) throw Error("Check failed");
    console.log(result);
  } else if (args.length===1 && args[0]==="inputs") {
    const skip=skipsYoutube();
    verifyInputs(await privateCheck(remote,{skip:skip || once}),skip || once);
  } else if (args.length===1 && args[0]==="youtube-pending") await endParked();
  else if (args[0]==="check" && (args.length===1 || (args.length===2 && ["--station","--gpu","--saved-inputs"].includes(args[1])))) {
    await loadBrand();
    const skip=skipsYoutube();
    if (skip && !args[1]) throw Error("Skipping YouTube needs saved inputs");
    await check(skip);
    if (args[1]) {
      console.log(skip ? "Relay verified. YouTube is left out." : "YouTube account and relay verified.");
      if (args[1]==="--gpu") {
        const {checkPlan}=await import("./gpu-droplet.mjs");
        const {relayArchive}=await import("./gpu.mjs");
        const [rate]=await Promise.all([operator ? operator.ask("plan") : checkPlan(),relayArchive()]);
        console.log("GPU plan available at $"+rate+"/h. No rental started.");
      }
      verifyInputs(await privateCheck(remote,{vps:args[1]==="--station",skip:skip || once}),skip || once);
      console.log((skip || once ? "Twitch and TikTok inputs" : "All three inputs")+" configured. No broadcast started.");
      if (!skip && once) console.log("A new YouTube input will be bound during camera setup.");
    } else console.log("YouTube and relay ready. Twitch and TikTok need signed-in Chrome.");
  } else if (args.length===2 && args[0]==="server-recover" && seat && studioSession(args[1])) {
    // Called with the relay operator lock and a cleanup-only seat. Recovery
    // cannot adopt a local show, a new session or another host's event.
    if (!await exists(file)) return;
    const show=await loadShow();
    if (show.server!==true || show.mode!=="gpu" || show.session!==args[1] ||
        await active("rax-tv-server")) throw Error("Unrelated or active studio");
    await finish(show);
  }
  else if (args.length===1 && ["cleanup","cleanup-worker"].includes(args[0])) {
    if (await exists(file)) {
      const show=await loadShow();
      if (show.server) throw Error("Use the server operator for this show");
      if (args[0]==="cleanup-worker") {
        if (show.mode!=="gpu" || !/^[0-9a-f]{32}$/.test(show.invocation) ||
            show.invocation!==process.env.INVOCATION_ID) throw Error("Unrelated worker");
      } else if (await active("rax-tv-studio")) throw Error("Still active");
      await finish(show);
    }
    if (args[0]==="cleanup") await endParked();
  } else if (args[0]==="--publish" && (args.length===2 || (args.length===3 && ["--saved-inputs","--station","--rent-gpu"].includes(args[2])) ||
           (args.length===4 && args[2]==="--set-channel-picture" && args[3].startsWith("/")))) {
    const manual=args[1]===untilCut && args[2]==="--rent-gpu";
    await publish(manual ? untilCut : studioMinutes(args[1]),args[3],args[2]);
  }
  else throw Error("Expected a studio command");
}
if (import.meta.main) main(process.argv.slice(2)).catch(async error=>{
  // Keep the cause where only the operator can read it. Never print it.
  const cache=join(homedir(),".cache/rax-tv");
  await mkdir(cache,{recursive:true,mode:0o700}).catch(()=>{});
  await writeFile(join(cache,"studio-error"),new Date().toISOString()+"\n"+(error?.stack || error)+"\n",{mode:0o600}).catch(()=>{});
  if (error.message!=="Incomplete outputs") console.error("Studio unavailable. Check rax-tv studio-status. Private details suppressed.");
  process.exitCode=1;
});
