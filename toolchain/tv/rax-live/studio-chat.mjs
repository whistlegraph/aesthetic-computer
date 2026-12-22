// No chat transcripts on disk, in service logs or in encoder overlays.
import { spawn } from "node:child_process";
import { createInterface } from "node:readline";
import { once } from "node:events";
import { pathToFileURL } from "node:url";
import { readFile } from "node:fs/promises";
import { setTimeout as wait } from "node:timers/promises";
import WebSocket from "ws";
import { originSocket } from "../../../rax/spectator-state.mjs";
import { viewerName } from "../../../rax/tiktok-chat.mjs";
import { filter } from "../../../shared/filter.mjs";
import { readComment } from "./live-voice.mjs";
import { signChallenge } from "./live-sign.mjs";
import { studioSession } from "./studio.mjs";
import { youtubeApi, myChannel, listenYoutube } from "./studio-youtube.mjs";

const networks = ["tiktok","youtube","twitch","instagram"];
const pause=(ms,signal)=>wait(ms,null,{signal}).catch(()=>{});

export function freshRows(now=Date.now) {
  const recent=new Map();
  return row=>{
    const time=now();
    if (!networks.includes(row?.source) || typeof row.text!=="string" ||
        typeof row.user!=="string" || !Number.isFinite(row.at) ||
        row.at<time-15000 || row.at>time+5000) return;
    const user=viewerName(row.user.replace(/^@/,""));
    const text=Array.from(row.text.normalize("NFKC").replace(/[\p{C}\s]+/gu," ").trim()).slice(0,140).join("");
    if (!text || !user) return;
    const join = row.join===true && row.source==="tiktok" && text==="+1 👋";
    const key=JSON.stringify([row.source,row.id || [user.toLowerCase(),text.toLowerCase()]]);
    if (recent.get(key)>time) return;
    recent.set(key,time+120000);
    if (recent.size>1024) recent.delete(recent.keys().next().value);
    // Deliberately strip external identity, roles, links to actions, and
    // host proof. No chat message can command a player or impersonate one.
    return {source:row.source,user:filter(user),text:filter(text),join,at:time};
  };
}

export function speakable(row) {
  return !row.join && /\p{L}/u.test(row.text) &&
    !/https?:|www\.|\w+\.\w{2,}|[\p{C}<>\[\]]|(.)\1{5,}|_{3,}|^[/!]/iu.test(row.text);
}

// Standalone host fallback until the running room supports studio comments.
// The output device belongs to the operator only. No microphone or loopback.
async function play(row,allowed,signal) {
  if (!speakable(row)) return false;
  const chunks=row.text.match(/.{1,64}(?:\s+|$)|.{1,64}/gu)||[];
  let heard=false;
  for (const chunk of chunks) {
    const pcm=await readComment(chunk.trim());
    if (!pcm?.length || !allowed() || signal.aborted) break;
    const sink=spawn("pacat",["--playback","--format=s16le","--rate=48000","--channels=1",
      "--client-name=raX","--stream-name=Bowl chat","--volume=38000"],
      {stdio:["pipe","ignore","ignore"],timeout:7800});
    const guard=setInterval(()=>{if (signal.aborted || !allowed()) sink.kill();},125);
    const ended=once(sink,"close");
    sink.stdin.on("error",()=>{});
    sink.stdin.end(pcm);
    try { const [code]=await ended; if (code!==0) break; heard=true; }
    finally {clearInterval(guard);}
  }
  return heard;
}

async function publicReaders(directory,emit,status,signal) {
  while (!signal.aborted) {
    const command="cd "+directory+"/chat && exec env RAX_TV_READER=1 RAX_TV_FOLLOW=1 node studio-listeners.mjs";
    const io={stdio:["pipe","pipe","ignore"]};
    const child=process.env.RAX_TV_ON_RELAY==="1" ? spawn("/bin/bash",["-ec",command],io)
      : spawn("ssh",["-T","-oBatchMode=yes","-oConnectTimeout=7",
        "-oServerAliveInterval=4","-oServerAliveCountMax=2","jasellite",command],io);
    const close=()=>{child.stdin.end();child.kill();};
    signal.addEventListener("abort",close,{once:true});
    let last=Date.now();
    const clock=setInterval(()=>{if (Date.now()-last>24000) close();},4000);
    child.stdin.on("error",()=>{});
    createInterface({input:child.stdout}).on("line",line=>{
      if (line.length>3500 || signal.aborted) return;
      try {
        const row=JSON.parse(line);
        last=Date.now();
        if (row.ping || !["tiktok","twitch"].includes(row.source)) return;
        if (row.status) status(row.source,row.status);
        else emit(row);
      } catch { /* private events never enter logs */ }
    });
    await once(child,"close").catch(()=>{});
    clearInterval(clock);
    signal.removeEventListener("abort",close);
    for (const name of ["tiktok","twitch"]) status(name,"lost");
    await pause(4500,signal);
  }
}

export async function hostRoom(state,signal,url=originSocket) {
  while (!signal.aborted) {
    const s=new WebSocket(url+"&camera=studio-chat",{handshakeTimeout:5500});
    const close=()=>s.terminate();
    signal.addEventListener("abort",close,{once:true});
    s.on("error",()=>{});
    let last=Date.now(), pending=false;
    const guard=setInterval(()=>{if (Date.now()-last>9000) close();},2500);
    s.on("message",raw=>{
      let m;
      last=Date.now();
      const prefix=raw.subarray(0,45).toString();
      if (!/^\{"type":"(presence|welcome|studio-ready|studio-receipt|beyond|voiced)"/.test(prefix)) return;
      try { m=JSON.parse(raw); } catch {return;}
      if (m.type==="welcome" && (m.seat!==-1 || m.room!=="origin")) return close();
      if (m.type==="welcome" && m.studioChallenge && !pending) {
        pending=true;
        signChallenge(m.studioChallenge,"studio-chat").then(proof=>{
          if (s.readyState===1) s.send(JSON.stringify({type:"studio-proof",proof}));
        }).catch(close);
      }
      if (m.type==="studio-ready") {
        state.forward = row=>{
          if (signal.aborted || s.readyState!==1 || s.bufferedAmount>16384) return;
          s.send(JSON.stringify({type:"studio-comment",source:row.source,
            user:row.user,text:row.text,join:row.join}));
        };
        console.log("Bowl chat authenticated");
      }
      if (m.type==="studio-receipt" && networks.includes(m.source)) {
        state.count[m.source].delivered++;
      }
      if (m.type==="presence" && Array.isArray(m.members))
        state.playing=m.members.some(p=>p.handle==="jeffrey" && p.seat>=0 && !p.idle);
      if (m.type==="beyond" && m.tvEye) state.lastEye=Date.now();
      if (m.type==="voiced" && m.seat>=0) state.speech=Date.now()+4500;
    });
    await new Promise(resolve=>s.once("close",resolve));
    clearInterval(guard);
    state.forward=null;
    state.lastEye=0;
    state.playing=false;
    signal.removeEventListener("abort",close);
    await pause(1800,signal);
  }
}

export async function studioChat({id,event,signal,local=true,api=youtubeApi(),onTikTok,manual=false,instagramEvents}) {
  const {directory}=studioSession(id);
  // A show can leave YouTube out. It has no event then, and no YouTube chat.
  if (event && await myChannel(api)!==event.channelId) throw Error("Wrong chat channel");
  const youtube=!event ? null : manual ? (await import("./studio-youtube-window.mjs")).listenYoutubeWindow : listenYoutube;
  const count=Object.fromEntries(networks.map(n=>[n,{state:"waiting",comments:0,joins:0,delivered:0,spoken:0}]));
  const state={count,lastEye:0,speech:0,playing:false,forward:null};
  const fresh=freshRows();
  const queue=[],joins=[];
  function status(name,next) {
    if (!networks.includes(name) || !["incoming","lost"].includes(next) || next===count[name].state) return;
    count[name].state=next;
    if (name==="tiktok") onTikTok?.(next);
    console.log(name,next);
  }
  const push=value=>{
    const row=fresh(value);
    if (!row || signal.aborted) return;
    count[row.source][row.join?"joins":"comments"]++;
    const target=row.join?joins:queue;
    if (target.length>=32) target.shift();
    target.push(row);
  };
  const active=()=>Date.now()-state.lastEye<2800;
  const localVoice=()=>local && !state.forward && active() && state.playing && Date.now()>state.speech;
  async function drain() {
    while (!signal.aborted) {
      if (!active() || !(queue.length+joins.length)) {await pause(150,signal);continue;}
      const row=queue.shift() || joins.shift();
      if (Date.now()-row.at>(row.join?5000:18000)) continue;
      if (state.forward) {
        state.forward(row);
        await pause(760,signal);
      } else if (!row.join && local && state.playing) {
        if (Date.now()<=state.speech) {queue.unshift(row);await pause(220,signal);continue;}
        try { if (await play(row,localVoice,signal)) count[row.source].spoken++; }
        catch {console.warn("Local speech unavailable");}
      }
    }
  }
  const report=()=>console.log("Readers",JSON.stringify({count,eye:active(),host:state.playing,
    mode:state.forward?"bowl":local?"local":"silent"}));
  const instagramComment=row=>{if(row?.source==="instagram")push(row);};
  const instagramStatus=value=>status("instagram",value);
  instagramEvents?.on("comment",instagramComment);
  instagramEvents?.on("status",instagramStatus);
  const timer=setInterval(report,15000);
  try {
    await Promise.all([publicReaders(directory,push,status,signal),hostRoom(state,signal),
      youtube?.(api,event,push,s=>status("youtube",s),signal),drain()]);
  } finally {
    instagramEvents?.off("comment",instagramComment);
    instagramEvents?.off("status",instagramStatus);
    clearInterval(timer);report();
  }
}

if (process.argv[1] && import.meta.url===pathToFileURL(process.argv[1]).href) {
  const stop=new AbortController();
  process.once("SIGTERM",()=>stop.abort());
  process.once("SIGINT",()=>stop.abort());
  try {
    const event=JSON.parse(await readFile(process.argv[3],"utf8"));
    await studioChat({id:process.argv[2],event,signal:stop.signal,local:process.argv[4]==="--local-voice"});
  } catch {console.error("Chat unavailable");process.exitCode=1; stop.abort();}
}
