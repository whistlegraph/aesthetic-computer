#!/usr/bin/env node
// Tells the Roblox raX room what its stream camera cannot know: how many are
// watching on TikTok, and what they say. Run beside the camera's recorder
// (roblox-screen.mjs live starts it) for as long as the show is up.
//
//   node roblox-chat.mjs live 180      the count and the comments
//   node roblox-chat.mjs counts 180    the count alone, with no browser
//
// The count is TikTok's public one (live-status.mjs), said every 40 seconds
// through roblox/titles/viewers.mjs, which the room keeps for 90. The comments
// are read by the signed-out public viewer (live-chat.mjs listenPublic: it
// never posts) and sent through roblox/titles/chat.mjs, which drops names,
// links and ways off Roblox. Arrivals are not sent. Nothing a viewer wrote is
// logged here, and no name or number of a viewer leaves this process.
import { fileURLToPath } from "node:url";
import { setTimeout as sleep } from "node:timers/promises";

export const EVERY = 40000;

// TikTok's room → the words for viewers.mjs, or null when it is not live.
// (A reduced answer has no count: "?" is drawn as LIVE.)
export function countWords(room) {
  if (!room) return null;
  const n = room.viewers;
  return "tiktok " + (Number.isInteger(n) && n >= 0 && n < 1e9 ? n : "?");
}

// A comment from the public viewer → what to hand the feed, or null.
export function commentWords(message) {
  if (!message || message.join === true || typeof message.text !== "string") return null;
  return { text: message.text, who: typeof message.user === "string" ? message.user : "" };
}

// Runs until `signal` aborts. Every part fails alone and quietly: the show
// does not depend on it.
export async function bridge({ slug = "rax", signal, chat = true, audience, viewers, listen, say,
    every = EVERY, wait = ms => sleep(ms, null, { signal }).catch(() => {}), log = console.log }) {
  let sent = 0, dropped = 0, reader;
  if (chat) {
    try {
      reader = listen(message => {
        const words = commentWords(message);
        if (!words) return;
        if (say(words.text, words.who)) sent++; else dropped++;
      }, state => log("Roblox chat reader: " + state));
    } catch { log("Roblox chat reader unavailable"); }
  }
  try {
    while (!signal.aborted) {
      try {
        const words = countWords(await audience());
        if (words && !signal.aborted) await viewers(slug, words);
      } catch { /* a count missed lapses in the room after 90 seconds */ }
      await wait(every);
    }
  } finally {
    await reader?.close?.().catch(() => {});
    log(`Roblox chat: ${sent} comments sent, ${dropped} not sent`);
  }
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [mode, seconds, slug = "rax"] = process.argv.slice(2);
  if (!["live", "counts"].includes(mode) || !(Number(seconds) >= 30 && Number(seconds) <= 3600) || !/^[a-z-]+$/.test(slug)) {
    console.error("Use: roblox-chat.mjs live|counts SECONDS");
    process.exit(2);
  }
  const stop = new AbortController();
  for (const name of ["SIGINT", "SIGTERM"]) process.on(name, () => stop.abort());
  setTimeout(() => stop.abort(), Number(seconds) * 1000).unref();
  const { publicAudience } = await import("./live-status.mjs");
  const { tell } = await import("../../../roblox/titles/viewers.mjs");
  let listen, say;
  if (mode === "live") {
    try {
      const { chatFeed, wire } = await import("../../../roblox/titles/chat.mjs");
      const { write } = await wire(slug);
      say = chatFeed(write);
      ({ listenPublic: listen } = await import("./live-chat.mjs"));
    } catch (error) { console.error("Roblox chat off: " + error.message); }
  }
  await bridge({ slug, signal: stop.signal, chat: !!(listen && say), audience: publicAudience, viewers: tell, listen, say });
  process.exit(0);
}
