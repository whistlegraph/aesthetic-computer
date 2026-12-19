#!/usr/bin/env node
// live.mjs — is the stream up, and who is watching, on every platform at once.
//
//   node toolchain/live/live.mjs                 one reading, as a table
//   node toolchain/live/live.mjs --watch [30]    a reading every N s; prints a
//                                                line when anything changes and
//                                                logs every reading as JSONL
//   node toolchain/live/live.mjs --json          one reading, as JSON
//   --handle whistlegraph   (default; --twitch / --tiktok / --youtube override one)
//
// Public pages only: no keys, no sign-in. Twitch through its web GQL, TikTok
// through its web room API, YouTube from the @handle/live page, rax from
// rax.ac's own /native-live.txt (home room people) and /origin-presence.
// Log: ~/.local/state/ac-live/<UTC date>.jsonl

import { appendFileSync, mkdirSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";

const args = process.argv.slice(2);
const flag = (name, fallback) => {
  const i = args.indexOf(`--${name}`);
  if (i < 0) return fallback;
  const next = args[i + 1];
  return next && !next.startsWith("--") ? next : true;
};

const HANDLE = flag("handle", "whistlegraph");
const HANDLES = {
  twitch: flag("twitch", HANDLE),
  tiktok: flag("tiktok", HANDLE),
  youtube: flag("youtube", HANDLE),
};
const WATCH = flag("watch", false);
const EVERY = Math.max(10, Number(WATCH === true ? 30 : WATCH) || 30) * 1000;
const UA =
  "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131 Safari/537.36";
const LOG_DIR = join(homedir(), ".local/state/ac-live");

async function text(url) {
  const res = await fetch(url, {
    headers: { "User-Agent": UA, "Accept-Language": "en" },
    signal: AbortSignal.timeout(15000),
  });
  if (!res.ok) throw new Error(`${res.status} ${url}`);
  return res.text();
}

// The Client-Id is the one twitch.tv's own web player sends; no account.
async function twitch(h) {
  const res = await fetch("https://gql.twitch.tv/gql", {
    method: "POST",
    headers: { "Client-Id": "kimne78kx3ncx6brgo4mv6wki5h1ko", "User-Agent": UA },
    body: JSON.stringify({ query: `{ user(login:${JSON.stringify(h)}){ stream{ viewersCount title createdAt } } }` }),
    signal: AbortSignal.timeout(15000),
  });
  if (!res.ok) throw new Error(`${res.status} twitch gql`);
  const stream = (await res.json())?.data?.user?.stream;
  return stream
    ? { live: true, viewers: stream.viewersCount, title: stream.title || null, since: stream.createdAt }
    : { live: false, viewers: null, title: null };
}

async function tiktok(h) {
  const body = JSON.parse(
    await text(`https://www.tiktok.com/api-live/user/room/?aid=1988&uniqueId=${encodeURIComponent(h)}&sourceType=54`),
  );
  const room = body?.data?.liveRoom;
  const live = room?.status === 2; // 2 = broadcasting, 4 = ended
  return {
    live,
    viewers: live ? room?.liveRoomStats?.userCount ?? null : null,
    title: live ? room?.title || null : null,
    since: live && room?.startTime ? new Date(room.startTime * 1000).toISOString() : null,
  };
}

async function youtube(h) {
  const page = await text(`https://www.youtube.com/@${encodeURIComponent(h)}/live`);
  const live = /"isLiveNow":true/.test(page);
  if (!live) return { live: false, viewers: null, title: null };
  const watching = page.match(/"originalViewCount":"(\d+)"/)?.[1];
  const id = page.match(/<link rel="canonical" href="https:\/\/www\.youtube\.com\/watch\?v=([\w-]+)"/)?.[1];
  const title = page.match(/<meta name="title" content="([^"]*)"/)?.[1] || null;
  const since = page.match(/"startTimestamp":"([^"]+)"/)?.[1] || null;
  return { live, viewers: watching ? Number(watching) : null, title, since, url: id ? `https://youtu.be/${id}` : null };
}

async function rax() {
  const [feed, presence] = await Promise.all([
    text("https://rax.ac/native-live.txt"),
    text("https://rax.ac/origin-presence").then(JSON.parse),
  ]);
  const people = Number(feed.match(/(\d+) people/)?.[1] ?? NaN);
  return { live: true, viewers: Number.isFinite(people) ? people : null, origin: presence?.active ?? null };
}

const SOURCES = {
  twitch: () => twitch(HANDLES.twitch),
  tiktok: () => tiktok(HANDLES.tiktok),
  youtube: () => youtube(HANDLES.youtube),
  rax,
};

async function reading() {
  const at = new Date().toISOString();
  const entries = await Promise.all(
    Object.entries(SOURCES).map(async ([name, get]) => {
      try {
        return [name, await get()];
      } catch (err) {
        return [name, { live: null, viewers: null, error: String(err.message || err) }];
      }
    }),
  );
  return { at, ...Object.fromEntries(entries) };
}

const total = (r) =>
  ["twitch", "tiktok", "youtube"].reduce((n, k) => n + (r[k].viewers || 0), 0);

function table(r) {
  const rows = Object.keys(SOURCES).map((k) => {
    const s = r[k];
    const state = s.error ? "error" : s.live ? "LIVE" : "off";
    const who = k === "rax" ? "rax.ac" : `@${HANDLES[k]}`;
    const detail = s.error || (k === "rax" ? `in home room · origin ${s.origin ?? "?"}` : s.title || "");
    return `${k.padEnd(8)} ${who.padEnd(16)} ${state.padEnd(6)} ${String(s.viewers ?? "–").padStart(5)}  ${detail}`;
  });
  return `${r.at.slice(11, 19)} UTC · stream viewers ${total(r)}\n${rows.join("\n")}`;
}

const summary = (r) =>
  Object.keys(SOURCES)
    .map((k) => `${k} ${r[k].error ? "err" : r[k].live ? r[k].viewers ?? "?" : "off"}`)
    .join(" · ");

function log(r) {
  mkdirSync(LOG_DIR, { recursive: true });
  appendFileSync(join(LOG_DIR, `${r.at.slice(0, 10)}.jsonl`), JSON.stringify(r) + "\n");
}

if (!WATCH) {
  const r = await reading();
  console.log(flag("json", false) ? JSON.stringify(r, null, 2) : table(r));
} else {
  let last = "";
  console.log(`watching every ${EVERY / 1000}s · log ${LOG_DIR}`);
  for (;;) {
    const r = await reading();
    log(r);
    const line = summary(r);
    if (line !== last) console.log(`${r.at.slice(11, 19)}  ${line}  · total ${total(r)}`);
    last = line;
    await new Promise((ok) => setTimeout(ok, EVERY));
  }
}
