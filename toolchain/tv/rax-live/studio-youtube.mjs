import { readFile, writeFile, access } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { createHash } from "node:crypto";
import { setTimeout as wait } from "node:timers/promises";

export const channelHandle = "@whistlegraph";
export const videoLink = id => "https://www.youtube.com/watch?v="+id;
const parts = "id,snippet,status,contentDetails";
const read = async file => JSON.parse(await readFile(file,"utf8"));

export function youtubeApi(folder=process.env.RAX_TV_YOUTUBE_DIR ||
    join(homedir(),"aesthetic-computer/aesthetic-computer-vault/youtube")) {
  let authorization, expires=0;
  async function token() {
    if (authorization && expires > Date.now()) return authorization;
    const raw = await read(join(folder,"client.json"));
    const credentials = raw.installed || raw.web || raw;
    const auth = await read(join(folder,"whistlegraph-token.json"));
    const result = await fetch("https://oauth2.googleapis.com/token",{
      method:"POST",body:new URLSearchParams({grant_type:"refresh_token",
        client_id:credentials.client_id, client_secret:credentials.client_secret,
        refresh_token:auth.refresh_token}),signal:AbortSignal.timeout(9000)});
    if (!result.ok) throw Error("YouTube authorization unavailable");
    const values = await result.json();
    if (!values.access_token) throw Error("YouTube authorization missing");
    expires=Date.now()+Math.max(30,values.expires_in-120)*1000;
    return authorization="Bearer "+values.access_token;
  }
  return async (resource,params={},method="GET",body) => {
    const endpoint = "https://www.googleapis.com/youtube/v3/"+resource+"?"+new URLSearchParams(params);
    const response = await fetch(endpoint,{method,signal:AbortSignal.timeout(15500),
      headers:{Authorization:await token(),"Content-Type":"application/json"},
      body:body ? JSON.stringify(body) : undefined});
    const value = response.status===204 ? {} : await response.json();
    if (!response.ok) {
      const reason=String(value.error?.errors?.[0]?.reason||"").replace(/[^a-zA-Z0-9_]/g,"").slice(0,40);
      const error=Error("YouTube "+resource+" "+response.status+" "+reason);
      if(response.status===403 && reason==="quotaExceeded")error.code="YOUTUBE_QUOTA";
      throw error;
    }
    return value;
  };
}

export async function myChannel(api) {
  const ch = (await api("channels",{mine:true,part:"snippet"})).items[0];
  if (ch?.snippet?.customUrl?.toLowerCase() !== channelHandle) throw Error("Wrong YouTube account");
  return ch.id;
}

// A saved key can already be bound to an unrelated auto-start broadcast.
// For a new server show, leave those bindings alone. No write on preflight.
export async function availableChannel(api) {
  const channelId=await myChannel(api);
  const active=await api("liveBroadcasts",{part:"id",broadcastStatus:"active",broadcastType:"all"});
  if (!channelId || active.nextPageToken || active.items?.length!==0)
    throw Error("YouTube channel busy or unavailable");
  return channelId;
}

export async function singleInput(api,channelId,title) {
  if (!channelId || channelId!==await availableChannel(api)) throw Error("YouTube account changed");
  const item=await api("liveStreams",{part:"id,snippet,cdn,status,contentDetails"},"POST",{
    snippet:{title:title+" "+new Date().toISOString()},
    cdn:{ingestionType:"rtmp",frameRate:"30fps",resolution:"720p"},
    contentDetails:{isReusable:false}});
  const {rtmpsIngestionAddress:server,streamName:key}=item?.cdn?.ingestionInfo ?? {};
  if (!item?.id || item.snippet?.channelId!==channelId || item.contentDetails?.isReusable!==false ||
      !["ready","inactive","created"].includes(item.status?.streamStatus) ||
      !/^rtmps:\/\/[ab]\.rtmps\.youtube\.com(?::443)?\/live2\/?$/.test(server) ||
      typeof key!=="string" || !/^[\w-]{10,160}$/.test(key))
    throw Error("Invalid single-use YouTube input");
  return {streamId:item.id, input:[server,key]};
}

export async function dedicatedStream(api,relayKeyDigest) {
  const [streams,active,upcoming]=await Promise.all([
    api("liveStreams",{mine:true,part:"snippet,cdn,status,contentDetails",maxResults:50}),
    ...["active","upcoming"].map(broadcastStatus=>api("liveBroadcasts",{
      part:parts,broadcastStatus,broadcastType:"all",maxResults:50}))]);
  const choices=streams.items.filter(s=>/\brax\b/i.test(s.snippet.title));
  if (choices.length!==1 || streams.nextPageToken || active.nextPageToken ||
      upcoming.nextPageToken || active.items.length) throw Error("YouTube channel busy or ambiguous");
  const [input]=choices;
  if (!input.contentDetails.isReusable || !["inactive","ready"].includes(input.status.streamStatus) ||
      upcoming.items.some(e => e.contentDetails.boundStreamId===input.id &&
        (e.contentDetails.enableAutoStart || e.status.privacyStatus!=="private")))
    throw Error("Rax input already in use");
  const hash=createHash("sha256").update(input.cdn.ingestionInfo.streamName).digest("hex");
  if (relayKeyDigest!==hash) throw Error("Wrong YouTube relay destination");
  return input.id;
}

export async function createShow(api,file,{title,description,channelId,streamId,autoStop=false}) {
  if (await access(file).then(()=>true,()=>false)) throw Error("Show already created");
  const created = await api("liveBroadcasts",{part:parts},"POST",{
    snippet:{title,description,categoryId:"20",scheduledStartTime:new Date(Date.now()+60000).toISOString()},
    status:{privacyStatus:"public",selfDeclaredMadeForKids:false},
    contentDetails:{monitorStream:{enableMonitorStream:false},enableAutoStart:false,enableAutoStop:autoStop,
      latencyPreference:"low",enableDvr:true,recordFromStart:true}});
  if (!/^[\w-]{11}$/.test(created.id)) throw Error("Missing YouTube event");
  const event={id:created.id,streamId,channelId,title};
  await writeFile(file,JSON.stringify(event),{mode:0o600,flag:"wx"});
  const b=await api("liveBroadcasts/bind",{id:event.id,streamId,part:parts},"POST");
  if (b.id!==event.id || b.snippet.channelId!==channelId || b.status.lifeCycleStatus!=="ready" ||
      b.contentDetails.boundStreamId!==streamId || b.contentDetails.enableAutoStart ||
      b.contentDetails.enableAutoStop!==autoStop) throw Error("Check YouTube event binding");
  return event;
}

export async function showStatus(api,event) {
  const b = (await api("liveBroadcasts",{id:event.id,part:parts})).items[0];
  if (b?.id !== event.id || b?.snippet?.channelId !== event.channelId || b?.contentDetails?.boundStreamId !== event.streamId ||
      b?.status?.privacyStatus !== "public") throw Error("Show binding changed");
  return b.status.lifeCycleStatus;
}

// An interrupted start must not leave a public upcoming card that then
// prevents the next show. Only privatize our own untouched, unstarted event.
export async function retireUpcoming(api,event) {
  const b=(await api("liveBroadcasts",{id:event.id,part:parts})).items[0];
  if (b?.id!==event.id || b?.snippet?.channelId!==event.channelId ||
      !event.title || b.snippet.title!==event.title || b.snippet.actualStartTime ||
      (b.contentDetails.boundStreamId && b.contentDetails.boundStreamId!==event.streamId) ||
      b.contentDetails.enableAutoStart || !["created","ready"].includes(b.status.lifeCycleStatus))
    return false;
  if(b.status.privacyStatus==="private") return true;
  if(b.status.privacyStatus!=="public") return false;
  const updated=await api("liveBroadcasts",{part:"id,status"},"PUT",{
    id:event.id,status:{privacyStatus:"private"}});
  if (updated.id!==event.id || updated.status?.privacyStatus!=="private")
    throw Error("Check upcoming event");
  return true;
}

export async function transition(api,event,status) {
  const phase = await showStatus(api,event);
  if (phase===status) return phase;
  if (status==="live" && phase==="ready") {
    const s=(await api("liveStreams",{id:event.streamId,part:"status"})).items[0];
    if (s?.status?.streamStatus!=="active" ||
        !["good","ok"].includes(s.status.healthStatus?.status)) return phase;
  } else if (status!=="complete" || phase!=="live") return phase;
  const b=await api("liveBroadcasts/transition",{id:event.id,part:parts,broadcastStatus:status},"POST");
  return b.status.lifeCycleStatus;
}

export function youtubeRow(row, since, now) {
  if (row?.snippet?.type!=="textMessageEvent" || typeof row.id!=="string") return;
  const at=Date.parse(row.snippet.publishedAt);
  if (!Number.isFinite(at) || at<since || at<now-15000 || at>now+5000) return;
  const user=row.authorDetails?.displayName, text=row.snippet?.textMessageDetails?.messageText;
  if (typeof user!=="string" || typeof text!=="string") return;
  return {source:"youtube",user:user.slice(0,128),text:text.slice(0,280),id:row.id,at};
}

export async function listenYoutube(api,event,emit,status,signal) {
  let pageToken, chat, delay = 0, retries=0;
  const since=Date.now();
  while (!signal.aborted) {
    await wait(delay,null,{signal}).catch(()=>{});
    if (signal.aborted) break;
    try {
      if (!chat) {
        const v=(await api("videos",{id:event.id,part:"snippet,liveStreamingDetails"})).items[0];
        if (v?.snippet.channelId!==event.channelId || v.snippet.liveBroadcastContent!=="live" ||
            !v.liveStreamingDetails?.activeLiveChatId) throw Error("No active chat");
        chat=v.liveStreamingDetails.activeLiveChatId;
      }
      const result=await api("liveChat/messages",{part:"id,authorDetails,snippet",liveChatId:chat,
        maxResults:200,...(pageToken && {pageToken})});
      if (signal.aborted) return;
      pageToken=result.nextPageToken;
      // Chat reads cost five units each. Stay inside the 15-second freshness
      // window while leaving room for the show controls and other broadcasts.
      delay=Math.max(12000,Number(result.pollingIntervalMillis)||5000);
      retries=0;
      status("incoming");
      for (const entry of result.items) {
        const row=youtubeRow(entry,since,Date.now());
        if (row) emit(row);
      }
    } catch {
      status("lost");
      pageToken=undefined;
      chat=undefined;
      delay=Math.min(60000,5000*2**Math.min(4,retries++));
    }
  }
}
