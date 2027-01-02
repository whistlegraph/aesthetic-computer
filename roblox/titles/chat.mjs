#!/usr/bin/env node
// Passes the stream's public comments to a title's servers, for the room's camera to draw on its own
// picture (rax/src/shared/LiveChat.luau is the other end; the room checks every line with Roblox's own
// filter before the camera is given it, and no player is shown any of it).
//
//   node chat.mjs rax "nice kickflip"
//
// The words only: no name, handle or number of whoever wrote them goes to Roblox. A line that names a
// way off Roblox (an address, another service, "add me", a telephone number) is not sent at all.
// The lines are kept 60 seconds in the room's memory map, as one item beside the viewers' (viewers.mjs):
//   live-chat    "k3f9a1 1798850000 tiktok nice kickflip\n…"     id, Unix seconds, service, words
import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { config, request } from '../../toolchain/robloxplorer/robloxplorer.mjs';

const here = import.meta.dirname;
// KEEP: the lines a signed-out screen keeps (rax/stream-wall.mjs:7). LONGEST: a comment's length in the
// room (rax/server.mjs:4023). EVERY: one comment each 700 ms (rax/server.mjs:4021). AGAIN: the same words
// from the same viewer are not said twice in two minutes (rax/tiktok-chat.mjs:42).
export const KEY = 'live-chat', FRESH = 60, KEEP = 6, LONGEST = 140, EVERY = 700, AGAIN = 120000;

// Ways off Roblox, which its Community Standards keep out of a game ("Directing Users Off-Platform",
// "Sharing Personal Information": links, and "usernames and handles not linked to Roblox").
const LINK = /https?:|www\.|[\p{L}\p{N}_-]+\.[\p{L}]{2,}/iu; // (toolchain/tv/rax-live/live-chat.mjs:338)
const ELSEWHERE = /\b(?:discord|snap\s?chat|snap|insta(?:gram)?|telegram|whats\s?app|tik\s?tok|you\s?tube|twitch|facebook|twitter|only\s?fans|kik|skype|we\s?chat|signal|reddit|e-?mail|gmail|(?:add|dm|text|call|follow|message|msg|find) me|my (?:@|user|username|handle|number|channel|page|link|bio))\b/i;
const NUMBER = /(?:\d[\s().+-]*){7,}/;

// A comment → the words the room is sent, or null for a comment that is not sent.
export function chatText(text) {
  if (typeof text !== 'string') return null;
  let words = text.slice(0, 2000).normalize('NFKC').replace(/[\p{C}\s]+/gu, ' '); // (rax/server.mjs:4023)
  if (/^\s*\//.test(words)) return null; // (a command is nobody's comment: rax/server.mjs:4299)
  // A name called out ("@somebody hi") loses the name. "#" and "|" are the room's own marks
  // (what Roblox's filter writes over a word, and the gap between lines it checks together).
  words = words.replace(/(^|\s)@\S*/g, '$1').replace(/[#|]/g, ' ').replace(/\s+/g, ' ').trim();
  words = Array.from(words).slice(0, LONGEST).join('').trim();
  if (!/[\p{L}\p{N}]/u.test(words) || LINK.test(words) || ELSEWHERE.test(words) || NUMBER.test(words)) return null;
  return words;
}

// The item ↔ its lines. A line that is wrong in any way is no line.
export const chatValue = lines => lines.map(({ id, at, service = 'tiktok', text }) => `${id} ${at} ${service} ${text}`).join('\n');
export function chatLines(value, now = Date.now()) {
  const lines = [];
  for (const row of typeof value === 'string' ? value.split('\n') : []) {
    const [, id, at, service, text] = row.match(/^([a-z0-9]{1,12}) (\d{1,12}) (tiktok) (.+)$/) || [];
    if (id && Math.abs(now / 1000 - at) <= FRESH && Array.from(text).length <= LONGEST) lines.push({ id, at: +at, service, text });
  }
  return lines.slice(-KEEP);
}

// The comments of one show, in order. add(words, who) → the line to send, or null: `who` tells two
// viewers apart here and goes nowhere. value() → the item as it stands, or "" when every line is old.
export function chatQueue({ now = Date.now, name = () => Math.random().toString(36).slice(2, 8).padEnd(6, '0') } = {}) {
  let lines = [], last = -Infinity;
  const said = new Map();
  const fresh = () => (lines = lines.filter(line => now() / 1000 - line.at <= FRESH).slice(-KEEP));
  return {
    add(words, who = '') {
      const text = chatText(words), time = now();
      if (!text || time - last < EVERY) return null;
      for (const [key, until] of said) { if (until > time) break; said.delete(key); }
      const key = String(who).toLowerCase() + '\n' + text.toLowerCase();
      if (said.has(key)) return null;
      said.set(key, time + AGAIN);
      if (said.size > 256) said.delete(said.keys().next().value);
      last = time;
      const line = { id: name(), at: Math.floor(time / 1000), service: 'tiktok', text };
      lines.push(line);
      fresh();
      return line;
    },
    take(old) { lines = [...old, ...lines]; fresh(); },
    lines: () => fresh().slice(),
    value: () => chatValue(fresh()),
  };
}

// Writes are gathered: the item is written at most once each `gap` ms, whole, however many comments came.
// → say(words, who) → the line, or null. `put(value)` writes the item; a write that fails is a write missed.
export function chatFeed(put, { queue = chatQueue(), gap = 2000, now = Date.now, later = setTimeout } = {}) {
  let wrote = -Infinity, waiting = false;
  const write = () => { waiting = false; wrote = now(); const value = queue.value(); if (value) Promise.resolve().then(() => put(value)).catch(() => {}); };
  return (words, who) => {
    const line = queue.add(words, who);
    if (line && !waiting) { waiting = true; later(write, Math.max(0, wrote + gap - now())); }
    return line;
  };
}

// The room's item: read() → its value or "", write(value).
export async function wire(slug) {
  const { target } = JSON.parse(readFileSync(resolve(here, slug, 'title.json'), 'utf8'));
  const { baked } = await import(pathToFileURL(resolve(here, slug, 'export.mjs')));
  const { key } = config(), { map } = baked();
  if (!target.universeId) throw new Error(`${slug} has no Roblox experience yet.`);
  if (!map) throw new Error(`${slug} has no wire: its export.mjs names no map.`);
  if (!key) throw new Error('Missing ROBLOX_API_KEY.');
  const call = (url, options = {}) => request(url, { ...options, headers: { 'x-api-key': key, 'Content-Type': 'application/json' } });
  const items = `https://apis.roblox.com/cloud/v2/universes/${target.universeId}/memory-store/sorted-maps/${map}/items`;
  return {
    read: () => call(`${items}/${KEY}`).then(item => typeof item?.value === 'string' ? item.value : '', () => ''),
    write(value) {
      const body = JSON.stringify({ value, ttl: `${FRESH}s` });
      return call(`${items}/${KEY}?allowMissing=true`, { method: 'PATCH', body }).catch(() => call(`${items}?id=${KEY}`, { method: 'POST', body }));
    },
  };
}

// One comment, by hand: it joins the lines already there.
export async function tell(slug, words) {
  const queue = chatQueue(), { read, write } = await wire(slug);
  const line = queue.add(words);
  if (!line) throw new Error('Not sent: no words in it, or it names a way off Roblox.');
  queue.take(chatLines(await read()));
  await write(queue.value());
  return { slug, line: chatValue([line]), keptSeconds: FRESH };
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [slug, ...words] = process.argv.slice(2);
  try {
    if (!slug || !words.length) throw new Error('node chat.mjs <slug> "a comment"');
    console.log(JSON.stringify(await tell(slug, words.join(' '))));
  } catch (error) { console.error(error.message); process.exitCode = 1; }
}
