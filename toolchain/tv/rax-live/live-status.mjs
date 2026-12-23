// One public check for all local terminals. No account session or ingest key.
import { execFile } from "node:child_process";
import { createHash } from "node:crypto";
import { mkdir, writeFile, rm } from "node:fs/promises";
import { homedir } from "node:os";
import { join } from "node:path";
import { promisify } from "node:util";
import { setTimeout as sleep } from "node:timers/promises";

const channel = "whistlegraph";
const dir = join(homedir(), ".cache", "rax-tv");
const marker = join(dir, "tiktok-live");
const run = promisify(execFile);

// The room comes as the live page's embedded state, or as the answer of the
// public room address that page itself asks (the same user and liveRoom).
function roomInfo(text) {
  const raw = text.match(/<script\b[^>]*\bid="SIGI_STATE"[^>]*>([\s\S]*?)<\/script>/)?.[1];
  if (raw) return JSON.parse(raw).LiveRoom?.liveRoomUserInfo;
  let answer;
  try { answer = JSON.parse(text); } catch { throw Error("No room data"); }
  if (answer?.statusCode !== 0 || !answer.data) throw Error("No room data");
  return answer.data;
}
function publicRoom(html) {
  const info = roomInfo(html);
  if (info?.user?.uniqueId !== channel || String(info.user.id) !== "6747493538319287301")
    throw Error("Unknown channel");
  if (info.liveRoom?.status === 4) return null;
  // Since 2026-12-20 TikTok often answers without the stream id, the stream
  // data or a real viewer count, but still with the account's room id. One
  // room id names one LIVE, so it identifies the broadcast in both answers.
  const id = /^[1-9][0-9]*$/, room = String(info.user.roomId), stream = String(info.liveRoom?.streamId);
  if (info.liveRoom?.status === 2 && (id.test(room) || id.test(stream)))
    return { ...info.liveRoom, key: id.test(room) ? "room:" + room : stream, reduced: !id.test(stream) };
  throw Error("Unknown room state");
}

export const isPublic = html => !!publicRoom(html);
// TikTok answers a plain request for the live page itself with a wait page
// (since 2026-12-20), so the room address is asked.
async function page() {
  const result = await fetch("https://www.tiktok.com/api-live/user/room/?aid=1988&sourceType=54&uniqueId=" + channel, {
    headers: { "user-agent": "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/140.0.0.0 Safari/537.36" },
    signal: AbortSignal.timeout(7000),
  });
  if (!result.ok) throw Error("Status unavailable");
  return result.text();
}

export const checkPublic = async () => isPublic(await page());

// Scope the dashboard's stop action to this specific broadcast. The
// signed playback URLs and original service identifiers stay in memory.
export function roomAudience(html) {
  const room = publicRoom(html);
  if (!room) return null;
  // (A reduced answer counts 0 viewers whoever is watching: say unknown.)
  return {session:createHash("sha256").update(channel+":"+room.key).digest("hex"),
    viewers:room.reduced ? undefined : room.liveRoomStats?.userCount};
}
export const publicAudience = async () => roomAudience(await page());
export const publicSession = async () => (await publicAudience())?.session ?? null;

// Read just the public playback path. The signed CDN URL stays in memory
// and is never passed to a subprocess, terminal, status file or log.
export async function publicFeed(signal, session) {
  const html = await page();
  const room = publicRoom(html);
  if (!room || (session && roomAudience(html)?.session!==session)) throw Error("Room unavailable");
  const sources = JSON.parse(room.streamData.pull_data.stream_data).data;
  const url = new URL(sources.hd?.main?.flv);
  if (url.protocol!=="https:" || url.port || url.username || url.password ||
      !/\.(?:tiktokcdn|tiktokcdn-us)\.com$/.test(url.hostname)) throw Error("Unavailable public feed");
  const response = await fetch(url,{signal,redirect:"error",headers:{
    "user-agent":"Mozilla/5.0","referer":"https://www.tiktok.com/",
  }});
  if (!response.ok) throw Error("Playback unavailable");
  return response.body;
}

export async function publicVideo(ms) {
  const signal = AbortSignal.timeout(ms);
  const body = await publicFeed(signal);
  const chunks = [];
  let size = 0;
  try {
    for await (const chunk of body) {
      chunks.push(chunk);
      size += chunk.length;
      if (size>28*1024*1024) break;
    }
  } catch (error) { if (!signal.aborted) throw error; }
  return Buffer.concat(chunks);
}

export async function markPublic(live) {
  await mkdir(dir, { recursive: true, mode: 0o700 });
  if (live === true) await writeFile(marker, channel, {mode: 0o600});
  else await rm(marker, {force: true});
}

async function monitor() {
  let next = 0;
  try {
    while (await run("systemctl", ["--user", "is-active", "--quiet", "rax-full-live.service", "rax-full-live-next.service"]).then(() => true, () => false)) {
      if (Date.now() >= next) {
        const live = await checkPublic().catch(() => null);
        if (live !== null) await markPublic(live);
        next = Date.now() + 15000;
      }
      await sleep(2000);
    }
  } finally {
    await rm(marker, { force: true });
  }
}

if (import.meta.main) await monitor();
