// Aggregate live counts only. Keep the operator's service IDs, grants, page
// responses and chat on this side of the signed station connection.
import { setTimeout as delay } from "node:timers/promises";
import { connectStation } from "./follow.mjs";
import { publicAudience } from "./live-status.mjs";

const periods = {tiktok:15000, youtube:30000, twitch:30000, instagram:15000};
function count(value) {
  if (typeof value==="string" && /^\d{1,9}$/.test(value)) value=Number(value);
  return Number.isInteger(value) && value>=0 && value<1e9 ? value : null;
}

export async function youtubeAudience(api,event) {
  const {items}=await api("liveBroadcasts",{id:event.id,part:"snippet,status,contentDetails,statistics"});
  const b=items?.[0];
  if (!b || b.id!==event.id || b.snippet?.channelId!==event.channelId ||
      b.contentDetails?.boundStreamId!==event.streamId || b.status?.privacyStatus!=="public" ||
      b.status.lifeCycleStatus!=="live") return null;
  return {viewers:count(b.statistics?.concurrentViewers)};
}

// Twitch's public channel page loads multiple unrelated channels and several
// partial records for the same stream. Only accept its actual viewer field.
export function twitchAudience(data) {
  if (!data || typeof data!=="object") return;
  if (data.login==="whistlegraph" && Object.hasOwn(data,"stream")) {
    if (data.stream===null) return null;
    if (data.stream?.__typename==="Stream" && Object.hasOwn(data.stream,"viewersCount"))
      return {viewers:count(data.stream.viewersCount)};
  }
  for (const child of Object.values(data)) {
    const result=twitchAudience(child);
    if (result!==undefined) return result;
  }
}

// Reuse an anonymous context for the lifetime of this show. Its HTTP cache
// keeps the channel's scripts local. No player stays open between readings.
function twitchReader(signal) {
  let browser,context;
  const close=async()=>{
    const old=browser;
    browser=context=null;
    await old?.close().catch(()=>{});
  };
  signal.addEventListener("abort",close,{once:true});
  async function read() {
    if (!browser?.isConnected()) {
      const {chromium}=await import("playwright-core");
      signal.throwIfAborted();
      browser=await chromium.launch({headless:true,channel:"chrome",
        args:["--mute-audio","--autoplay-policy=user-gesture-required"]});
      if (signal.aborted) return close();
      context=await browser.newContext({serviceWorkers:"block"});
    }
    const page=await context.newPage();
    try { return await samplePage(page); }
    finally { await page.close().catch(()=>{}); }
  }
  async function samplePage(page) {
    // Block video and audio before navigation, including HLS accessed by JS.
    const network=await context.newCDPSession(page);
    await network.send("Network.enable");
    await network.send("Network.setBlockedURLs",{urls:["*ttvnw.net/*","*live-video.net/*","*ttv-cdn.net/*",
      "*.m3u8*","*.ts","*.mp4*","*.m4s*","*.webp*","*.jpg*","*.jpeg*","*.woff*","*.png*","*.gif*"]});
    const sample=Promise.withResolvers();
    page.on("response",async response=>{
      if (!response.ok() || new URL(response.url()).origin!=="https://gql.twitch.tv") return;
      try {
        const value=twitchAudience(await response.json());
        if (value!==undefined) sample.resolve(value);
      } catch { /* ignore unrelated responses */ }
    });
    await page.goto("https://www.twitch.tv/whistlegraph",{waitUntil:"domcontentloaded",timeout:16000});
    return Promise.race([sample.promise,delay(7500,undefined,{signal,ref:false})]);
  }
  // Say once a show why Twitch has no count. Every retry after stays quiet.
  let told=false;
  const tell=why=>{
    if (!told && !signal.aborted) console.warn("Twitch audience unavailable: "+why);
    told=true;
  };
  return async()=>{
    try {
      const sample=await read();
      if (sample===undefined) tell("no count on the channel page");
      return sample;
    } catch (error) {
      tell(String(error?.message ?? error).split("\n")[0].slice(0,200));
      await close();
    }
  };
}

export function audienceState(now=Date.now) {
  const last=new Map();
  function update(name,sample) {
    if (!Object.hasOwn(periods,name) || sample===undefined) return;
    if (sample===null) last.delete(name);
    else last.set(name,{at:now(),value:count(sample.viewers)});
  }
  function read() {
    const studio={};
    for (const [name,ms] of Object.entries(periods)) {
      const row=last.get(name);
      if (!row) continue;
      const age=now()-row.at;
      if (age>=0 && age<ms*3) studio[name]=age<ms*1.5 ? row.value : null;
    }
    return studio;
  }
  return {update,read};
}

export async function studioAudience({show,api,signal,chat=()=>"off",onTwitch,
  tiktok=publicAudience,twitch=twitchReader(signal),connect=connectStation,state=audienceState()}) {
  const pause=ms=>delay(ms,null,{signal}).catch(()=>{});
  async function poll(name,read) {
    while (!signal.aborted) {
      const start=Date.now();
      try {
        const sample=await read();
        if (signal.aborted) return;
        state.update(name,sample);
        if (name==="twitch" && sample && onTwitch) {
          await onTwitch();
          onTwitch=null;
        }
      } catch { /* transient errors expire independently per channel */ }
      await pause(Math.max(1000,periods[name]-(Date.now()-start)));
    }
  }
  function receive() {
    const studio=state.read();
    // Older games only understand the TikTok phase.
    return Object.hasOwn(studio,"tiktok") ? {phase:"live",chat:chat(),studio} :
      {phase:"unknown",chat:"off",studio};
  }
  async function station() {
    while (!signal.aborted) {
      const socket=connect({receive});
      const close=()=>socket.terminate();
      signal.addEventListener("abort",close,{once:true});
      await new Promise(resolve=>socket.once("close",resolve));
      signal.removeEventListener("abort",close);
      await pause(3000);
    }
  }
  await Promise.all([station(),poll("tiktok",async()=>{
    if (!show.tiktok) return null;
    const room=await tiktok();
    return room?.session===show.tiktok ? room : null;
  }),show.event && poll("youtube",()=>youtubeAudience(api,show.event)),poll("twitch",twitch)]);
}
