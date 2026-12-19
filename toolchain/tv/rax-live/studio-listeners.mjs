// Runs on Jasellite. Both viewers are public and signed out. Only parsed
// comments go to the operator over the pipe. Do not store the pipe in logs.
import { chromium } from "playwright-core";
import { setTimeout as delay } from "node:timers/promises";
import { pathToFileURL } from "node:url";
import { listenPublic } from "./live-chat.mjs";

export function twitchLine(line, now = Date.now()) {
  if (typeof line !== "string" || line.length > 8192) return;
  const match = /^@([^ ]+) :([a-zA-Z0-9_]{1,25})![^ ]+ PRIVMSG #whistlegraph :(.+)$/.exec(line);
  if (!match) return;
  const tags = new Map(match[1].split(";").map(pair => pair.split("=",2)));
  const at = Number(tags.get("tmi-sent-ts"));
  const id = tags.get("id");
  if (!Number.isSafeInteger(at) || at < now - 15000 || at > now + 5000 ||
      !/^[a-f0-9-]{30,40}$/i.test(id || "")) return;
  return {source:"twitch", id, user:match[2], text:match[3].slice(0,280), at};
}

export async function listenTwitch(emit, state, signal) {
  const pause = ms => delay(ms, null, {signal}).catch(()=>{});
  while (!signal.aborted) {
    let browser;
    const close = () => browser?.close().catch(()=>{});
    try {
      browser = await chromium.launch({headless:true,channel:"chrome",
        args:["--mute-audio","--disable-background-timer-throttling"]});
      signal.addEventListener("abort",close,{once:true});
      if (signal.aborted) break;
      const page = await browser.newPage();
      let current, ready = false;
      page.on("websocket", socket => {
        const url = new URL(socket.url());
        if (url.protocol !== "wss:" || !url.hostname.endsWith(".twitch.tv")) return;
        socket.on("framereceived", ({payload}) => {
          if (typeof payload !== "string" || payload.length > 131072) return;
          for (const line of payload.split(/\r?\n/)) {
            if (/^(@[^ ]+ )?:[^ ]+ (ROOMSTATE|JOIN) #whistlegraph$/.test(line)) {
              current = socket;
              if (!ready) state("incoming");
              ready = true;
              continue;
            }
            if (current !== socket || !ready) continue;
            const row = twitchLine(line);
            if (row) emit(row);
          }
        });
        socket.on("close",()=>{if (current===socket) ready=false;});
      });
      await page.goto("https://www.twitch.tv/popout/whistlegraph/chat?popout=", {
        waitUntil:"domcontentloaded",timeout:18000});
      for (let i=0; i<50 && !signal.aborted && !ready; i++) await pause(300);
      while (ready && !signal.aborted && !page.isClosed()) await pause(1500);
    } catch { /* no URL or text in diagnostics */ }
    finally {
      state("lost");
      signal.removeEventListener("abort",close);
      await close();
    }
    if (!signal.aborted) await pause(6000);
  }
}

async function serve() {
  if (process.stdout.isTTY || process.env.RAX_TV_READER !== "1")
    throw Error("Use the studio operator");
  const end = new AbortController();
  // Keep operational messages off the private event stream.
  console.log = console.warn = () => {};
  const send = row => {
    if (!end.signal.aborted && !process.stdout.destroyed && process.stdout.writableLength < 32768)
      process.stdout.write(JSON.stringify(row)+"\n");
  };
  const state = source => status => send({source,status});
  const tt = listenPublic(row => send({source:"tiktok",user:row.user,text:row.text,
    join:row.join===true,at:Date.now(),id:row.commentId}),state("tiktok"));
  const tw = listenTwitch(send,state("twitch"),end.signal);
  const close = () => end.abort();
  process.once("SIGTERM",close);
  process.once("SIGHUP",close);
  process.stdin.once("end",close);
  process.stdin.once("error",close);
  process.stdout.once("error",close);
  process.stdin.resume();
  const heartbeat = setInterval(()=>send({ping:Date.now()}),4000);
  await new Promise(resolve=>end.signal.addEventListener("abort",resolve,{once:true}));
  clearInterval(heartbeat);
  await Promise.allSettled([tt.close(),tw]);
  process.stdin.destroy();
}

if (process.argv[1] && import.meta.url===pathToFileURL(process.argv[1]).href)
  serve().catch(()=>{process.exitCode=1;});
