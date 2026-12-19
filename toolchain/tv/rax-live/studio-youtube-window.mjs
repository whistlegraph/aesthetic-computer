// For long shows, read the channel's live chat window on a private display.
// The operator keeps its API grant for status and ending the broadcast.
import {spawn} from "node:child_process";
import {createInterface} from "node:readline";
import {setTimeout as pause} from "node:timers/promises";
import {fileURLToPath} from "node:url";
import {chromium} from "playwright-core";

const path=fileURLToPath(import.meta.url);
const publicId=id=>typeof id==="string" && /^[A-Za-z0-9_-]{11}$/.test(id);
const delay=(ms,signal)=>pause(ms,null,{signal}).catch(()=>{});

// Read the ordinary text messages that are on screen. Skip the initial chat
// history, donations, member events and pinned messages, just like youtubeRow.
export function visibleChatRows() {
  const list=document.querySelector("yt-live-chat-item-list-renderer #items");
  if (!list || document.querySelector("yt-live-chat-unavailable-message-renderer")) return null;
  const rows=[];
  for (const el of [...list.querySelectorAll("yt-live-chat-text-message-renderer")].slice(-64)) {
    if (el.hidden || el.hasAttribute("is-deleted") || !el.getClientRects().length) continue;
    const label=el.querySelector("#author-name"), body=el.querySelector("#message");
    if (!label || !body) continue;
    const user=label.textContent.trim().slice(0,128);
    const text=Array.from(body.childNodes,node=>node.nodeName==="IMG" ? node.alt : node.textContent)
      .join("").trim().slice(0,280);
    const id=el.id || el.data?.id;
    const at=Math.floor(Number(el.data?.timestampUsec)/1000);
    if (user && text && typeof id==="string" && id.length>0 && id.length<=256)
      rows.push({id,user,text,at:Number.isSafeInteger(at) ? at : null});
  }
  return rows;
}

export function newChatRows(now=Date.now) {
  const seen=new Set();
  let initial=true;
  const since=now();
  return rows=>{
    const fresh=[],time=now();
    for (const row of rows) {
      if (seen.has(row.id)) continue;
      seen.add(row.id);
      if (seen.size>512) seen.delete(seen.values().next().value);
      const at=row.at ?? time;
      if (initial || !Number.isFinite(at) || at<since || at<time-15000 || at>time+5000) continue;
      fresh.push({source:"youtube",id:row.id,user:row.user,text:row.text,at});
    }
    initial=false;
    return fresh;
  };
}

export async function chatWindow(id,emit,status,signal) {
  if (!publicId(id)) throw Error("Invalid broadcast");
  const browser=await chromium.launch({channel:"chrome",headless:false,timeout:16000,
    args:["--ozone-platform=x11","--mute-audio","--autoplay-policy=user-gesture-required"]});
  const close=()=>browser.close().catch(()=>{});
  signal.addEventListener("abort",close,{once:true});
  try {
    signal.throwIfAborted();
    const page=await browser.newPage({serviceWorkers:"block",locale:"en-US"});
    let activity=Date.now();
    page.on("response",r=>{
      const url=new URL(r.url());
      // The chat window can keep a response open for half a minute.
      if (r.ok() && url.origin==="https://www.youtube.com" &&
          /\/live_chat\/get_live_(?:chat|interactivity)$/.test(url.pathname))
        activity=Date.now();
    });
    await page.route("**/*",route=>{
      const request=route.request();
      if (["media","image","font"].includes(request.resourceType()) ||
          new URL(request.url()).hostname.endsWith(".googlevideo.com")) return route.abort();
      return route.continue();
    });
    const url="https://www.youtube.com/live_chat?is_popout=1&v="+id;
    await page.goto(url,{waitUntil:"domcontentloaded",timeout:20000});
    const filter=page.locator("yt-live-chat-header-renderer yt-sort-filter-sub-menu-renderer").first();
    await filter.waitFor({timeout:14000});
    if (/^top chat$/im.test(await filter.innerText())) {
      await filter.click({timeout:4000});
      await page.locator("tp-yt-paper-item").getByText("Live chat",{exact:true})
        .filter({visible:true}).click({timeout:4000});
    }
    await page.waitForFunction(()=>document.querySelector("yt-live-chat-item-list-renderer #items") &&
      /^live chat$/im.test(document.querySelector("yt-live-chat-header-renderer yt-sort-filter-sub-menu-renderer")?.innerText || ""),
      null,{timeout:12000});
    await delay(1700,signal);
    const read=newChatRows();
    let lastReport=0;
    while (!signal.aborted && !page.isClosed() && Date.now()-activity<95000) {
      const current=new URL(page.url());
      if (current.origin!=="https://www.youtube.com" || current.pathname!=="/live_chat" ||
          current.searchParams.get("v")!==id) throw Error("Chat changed");
      const rows=await page.evaluate(visibleChatRows);
      if (!rows) throw Error("Chat unavailable");
      for(const row of read(rows)) if (!signal.aborted) emit(row);
      if (Date.now()-lastReport>5000) { lastReport=Date.now(); status("incoming"); }
      await delay(650,signal);
    }
  } finally {
    signal.removeEventListener("abort",close);
    await close();
  }
}

export async function listenYoutubeWindow(api,event,emit,status,signal) {
  if (!publicId(event?.id)) throw Error("Invalid broadcast");
  let checked=false,backoff=5000;
  while (!signal.aborted) {
    try {
      if (!checked) {
        const v=(await api("liveBroadcasts",{id:event.id,part:"snippet,status,contentDetails"})).items?.[0];
        if (v?.id!==event.id || v.snippet?.channelId!==event.channelId ||
            v.contentDetails?.boundStreamId!==event.streamId || v.status?.privacyStatus!=="public" ||
            v.status.lifeCycleStatus!=="live") throw Error("Unconfirmed broadcast");
        checked=true;
      }
      if (signal.aborted) break;
      const child=spawn("xvfb-run",["--auto-servernum",process.execPath,path,event.id],{
        stdio:["pipe","pipe","ignore"],env:{PATH:process.env.PATH,HOME:process.env.HOME,RAX_TV_CHAT_WINDOW:"1"}});
      let last=Date.now();
      const close=()=>child.stdin.end();
      const watch=setInterval(()=>{if(Date.now()-last>45000)close();},5000);
      signal.addEventListener("abort",close,{once:true});
      child.stdin.on("error",()=>{});
      createInterface({input:child.stdout}).on("line",line=>{
        if (signal.aborted || line.length>3500) return;
        try {
          const row=JSON.parse(line);
          if (row.ready===true) {last=Date.now();backoff=5000;status("incoming");}
          else if (row.source==="youtube" && typeof row.id==="string") emit(row);
        } catch { /* Keep comments out of logs. */ }
      });
      await new Promise(resolve=>{child.once("error",resolve);child.once("close",resolve);});
      clearInterval(watch);
      signal.removeEventListener("abort",close);
    } catch { /* Retry transient authorization or browser failures. */ }
    if (signal.aborted) break;
    status("lost");
    await delay(backoff,signal);
    backoff=Math.min(60000,2*backoff);
  }
}

if (import.meta.main) {
  if (process.env.RAX_TV_CHAT_WINDOW!=="1" || process.stdout.isTTY) process.exit(2);
  const ctrl=new AbortController();
  const stop=()=>ctrl.abort();
  process.stdin.resume();
  process.stdin.on("end",stop);
  process.once("SIGTERM",stop);
  process.stdout.on("error",stop);
  const send=row=>{
    if (!ctrl.signal.aborted && process.stdout.writableLength<32768)
      process.stdout.write(JSON.stringify(row)+"\n");
  };
  try {await chatWindow(process.argv[2],send,()=>send({ready:true}),ctrl.signal);}
  catch {if(!ctrl.signal.aborted)process.exitCode=1;}
  finally {process.stdin.destroy();}
}
