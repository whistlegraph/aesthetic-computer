// Neo's local MP3 station. Prepare once, then broadcast the prepared frames.
import { runDesk } from "./acjockey.mjs";
import { indexAudio } from "./frames.mjs";
import { prepareTransitions } from "./transitions.mjs";
import { WarmRelay } from "./relay.mjs";
import { stationFeeds } from "../../system/public/aesthetic.computer/lib/station-feeds.mjs";
import { createServer } from "node:http";
import { spawnSync } from "node:child_process";
import { createHash, randomUUID } from "node:crypto";
import { existsSync, mkdirSync, readFileSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { homedir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const here = (path) => fileURLToPath(new URL(path, import.meta.url));
const cache = process.env.AC_RADIO_CACHE || join(homedir(), "Library/Caches/ac-radio");
const manifest = join(cache, "program.json");
async function prepare() {
  const playlist = JSON.parse(readFileSync(process.argv[3] || here("./playlist.json"), "utf8"));
  const catalog = JSON.parse(readFileSync(here("../../system/public/pop.aesthetic.computer/releases/catalog.json"), "utf8"));
  if (!Array.isArray(playlist) || !playlist.length) throw new Error("Playlist is empty");
  function releaseItem({ track, dj, mix, delivery = "shout", source, title, artist, credits }) {
    if (source !== undefined) {
      const url = new URL(source);
      if (url.origin !== "https://assets.aesthetic.computer" || !title || !artist || !credits ||
          track !== undefined || dj !== undefined) throw new Error("Invalid guest track: " + title);
      return { title, artist, credits, url: url.href, mix };
    }
    if (typeof dj === "string" && dj.trim() && !track) {
      if (delivery && delivery !== "shout") throw Error("Unknown DJ delivery: " + delivery);
      return { title: "Jeffrey · Station ID", dj, delivery };
    }
    const release = catalog.tracks.find((entry) => entry.slug === track);
    if (!release?.audio || dj !== undefined) throw new Error(`Invalid playlist entry: ${track}`);
    return { title: release.title, url: release.audio, artist: release.artist, credits: release.credits, mix };
  }
  const program = [], scores = new Map();
  let announce;
  for (const row of playlist) {
    if (row.clock === undefined && !row.aesel) {
      program.push(releaseItem(row));
      continue;
    }
    const { openRadioDesk, resolveClock } = await import("./dj.mjs");
    let item, facts, credit;
    if (row.clock !== undefined) {
      if (Object.keys(row).some(k => !["clock", "mix"].includes(k))) throw Error("Invalid clock playlist entry");
      const clock = await resolveClock(row.clock);
      ({ item, facts, credit } = clock);
      item.mix = row.mix;
      scores.set(item.audioKey, clock.score);
    } else {
      if (row.dj !== undefined || row.aesel !== true) throw Error("Expected a track for the Aesel DJ");
      item = releaseItem(row);
      const release = catalog.tracks.find(entry => entry.slug === row.track);
      facts = { title: item.title, artist: item.artist, credits: item.credits, album: release?.album,
        bpm: release?.bpm, key: release?.key, meter: release?.meter, released: release?.released };
      credit = item.title + " by " + item.artist + ".";
    }
    announce ||= await openRadioDesk();
    program.push(await announce({ facts, credit }), item);
  }
  mkdirSync(cache, { recursive: true });
  for (const item of program) {
    // The v4 model interprets inline performance tags. Repeat the direction
    // per phrase so the track announcement keeps the energy of the call sign.
    const shouted = item.delivery === "shout";
    const spoken = shouted ? item.dj.match(/[^.!?]+[.!?]*/g)
      .map(line => "[shouting excitedly] " + line.trim().toUpperCase()).join(" ") : item.dj;
    const direction = shouted ? ["--style", "1", "--stability", "0", "--similarity", "0.9", "--speed", "1.06"] : ["--stability", "0.55"];
    const seed = shouted ? JSON.stringify([spoken, direction]) : item.dj || item.audioKey || item.url;
    const key = createHash("sha256").update(seed).digest("hex").slice(0, 24);
    item.file = key + ".mp3";
    const target = join(cache, item.file);
    if (existsSync(target)) continue;
    let data;
    if (item.dj) {
      const script = join(cache, key + ".txt");
      const voice = join(cache, key + "-voice.mp3");
      writeFileSync(script, spoken + "\n");
      const result = spawnSync(process.execPath, [here("../bin/say.mjs"), script, "--out", voice,
        ...direction, "--timestamps"], { stdio: "inherit" });
      if (result.error) throw result.error;
      if (result.status !== 0) throw new Error("Station ID synthesis failed");
      data = readFileSync(voice);
    } else if (item.clock) {
      const { renderClock } = await import("./clock.mjs");
      data = renderClock(scores.get(item.audioKey));
    } else {
      const response = await fetch(item.url, { signal: AbortSignal.timeout(180000) });
      if (!response.ok) throw new Error(`HTTP ${response.status} fetching ${item.title}`);
      data = Buffer.from(await response.arrayBuffer());
      if (!new URL(item.url).pathname.toLowerCase().endsWith(".mp3")) {
        // Some M4A masters keep their sample table after the audio and require seeking.
        const sourceFile = join(cache, randomUUID() + ".source");
        try {
          writeFileSync(sourceFile, data);
          const encoded = spawnSync("ffmpeg", ["-v", "error", "-nostdin", "-i", sourceFile, "-vn",
            "-ar", "44100", "-ac", "2", "-c:a", "libmp3lame", "-b:a", "192k", "-reservoir", "0",
            "-f", "mp3", "pipe:1"], { maxBuffer: 64 * 1024 * 1024 });
          if (encoded.error || encoded.status !== 0)
            throw encoded.error || new Error(`Encoding ${item.title}: ${encoded.stderr}`);
          data = encoded.stdout;
        } finally { rmSync(sourceFile, { force: true }); }
      }
    }
    indexAudio(data);
    const tmp = target + "." + randomUUID();
    writeFileSync(tmp, data);
    renameSync(tmp, target);
  }
  const prepared = await prepareTransitions(program, cache);
  const temporary = manifest + "." + randomUUID();
  writeFileSync(temporary, JSON.stringify(prepared));
  renameSync(temporary, manifest);
  console.log(`Prepared ${prepared.length} items in ${cache}`);
}

// A finite, seekable MP3 supports native playback and a direct download.
export function sendClip(req, res, data) {
  let start = 0, end = data.length - 1;
  const range = req.headers.range;
  if (range) {
    const match = /^bytes=(\d*)-(\d*)$/.exec(range);
    if (match && (match[1] || match[2])) {
      if (match[1]) {
        start = Number(match[1]);
        if (match[2]) end = Math.min(end, Number(match[2]));
      } else start = Math.max(0, data.length - Number(match[2]));
    } else start = data.length;
    if (start > end) {
      res.writeHead(416, { "Content-Range": "bytes */" + data.length }).end();
      return;
    }
    res.setHeader("Content-Range", `bytes ${start}-${end}/${data.length}`);
  }
  res.writeHead(range ? 206 : 200, { "Content-Type": "audio/mpeg", "Accept-Ranges": "bytes",
    "Content-Length": end - start + 1 });
  res.end(req.method === "HEAD" ? undefined : data.subarray(start, end + 1));
}

// 💬 Subtitles for the DJ's lines (2026-12-03, @jeffrey: "we dont need to
// transcribe we can send that subtitle data outright"): the line as written,
// cut into short pieces and laid over the voice by their length. A DJ link
// speaks from its start for `voiceMs` (transitions.mjs); a lone station ID is
// all voice.
const CUE_CHARS = 48;
function djCues(item) {
  if (typeof item.dj !== "string" || !item.dj.trim()) return [];
  const voiceMs = item.voiceMs || (item.transition ? Math.max(1000, item.duration - 2240) : item.duration);
  const pieces = [];
  for (const sentence of item.dj.trim().match(/[^.!?]+[.!?]*/g) || []) {
    let line = "";
    for (const word of sentence.trim().split(/\s+/)) {
      if (line && (line + " " + word).length > CUE_CHARS) { pieces.push(line); line = word; }
      else line = line ? line + " " + word : word;
    }
    if (line) pieces.push(line);
  }
  const total = pieces.reduce((n, p) => n + p.length + 4, 0);
  let at = 0;
  return pieces.map((text) => {
    const ms = Math.round(voiceMs * (text.length + 4) / total), cue = { at, ms, text };
    at += ms;
    return cue;
  });
}

function serve() {
  const listeners = new Set(), captioners = new Set();
  let duration = 0;
  const program = JSON.parse(readFileSync(manifest, "utf8")).map((item) => {
    const data = readFileSync(join(cache, item.file));
    const index = indexAudio(data);
    if (item.fromFrame || item.toFrame) {
      index.offsets = index.offsets.slice(item.fromFrame || 0, (item.toFrame ?? index.offsets.length - 1) + 1);
      index.duration = Math.ceil((index.offsets.length - 1) * index.frameMs);
    }
    const start = duration;
    duration += index.duration;
    const placed = { ...item, ...index, start, end: duration, data };
    placed.cues = djCues(placed);
    return placed;
  });
  if (!duration) throw new Error("Empty station program");
  const dj = program.find(item => item.demoFile && item.voiceFile);
  const clips = new Map();
  if (dj) {
    clips.set("/ac-radio/transition.mp3", readFileSync(join(cache, dj.demoFile)));
    clips.set("/ac-radio/jeffrey.mp3", readFileSync(join(cache, dj.voiceFile)));
  }
  let start = performance.now();
  const playhead = () => Math.floor(performance.now() - start);
  const trackAt = (ms) => program.find((item) => item.end > ms % duration);
  let next = 0, resumed = true;
  const nextLink = (now) => {
    const links = program.filter(item => item.transition);
    return links.find(item => item.start > now % duration) || links[0] || program[0];
  };
  runDesk(process.env.AC_RADIO_CONTROL, () => {
    const now = playhead();
    return { onAir: trackAt(now).title, remainingSeconds: Math.ceil((trackAt(now).end - now % duration) / 1000),
      next: nextLink(now).title, listeners: listeners.size, rundown: program.map(item => item.title) };
  }, () => {
    const target = nextLink(playhead());
    start = performance.now() - target.start;
    next = target.start;
  });
  setInterval(() => {
    const now = playhead();
    // Resume at the live edge after sleep or a period with no listeners.
    if (!listeners.size || now - next > 1000) { next = now; resumed = true; }
    while (listeners.size && next < now) {
      const song = trackAt(next);
      const pos = next % duration - song.start;
      const stop = Math.min(now - next + pos, song.duration);
      const first = Math.floor(pos / song.frameMs);
      const last = Math.min(song.offsets.length - 1, Math.floor(stop / song.frameMs));
      const block = song.data.subarray(song.offsets[first], song.offsets[last]);
      for (const res of listeners) {
        if (res.writableLength > 128 * 1024) res.destroy();
        else res.write(block);
      }
      // A line goes out with the audio it is said over.
      // (Picked up again mid-line, the rest of that line goes too.)
      for (const cue of song.cues) {
        if (cue.at >= pos && cue.at < stop) caption(cue.text, cue.ms);
        else if (resumed && cue.at < pos && pos < cue.at + cue.ms) caption(cue.text, cue.at + cue.ms - pos);
      }
      resumed = false;
      next += stop - pos;
    }
  }, 100).unref();

  function caption(text, ms) {
    const line = "data: " + JSON.stringify({ text, ms }) + "\n\n";
    for (const res of captioners) {
      if (res.writableLength > 64 * 1024) res.destroy();
      else res.write(line);
    }
  }
  setInterval(() => { for (const res of captioners) res.write(": keep\n\n"); }, 15000).unref();

  const relays = new Map([...stationFeeds].map(([name, url]) => [name, new WarmRelay(url)]));
  const playerPath = here("../../system/public/ac-radio/index.html");
  const livePrefix = "/api/radio-live/";
  const server = createServer((req, res) => {
    const address = new URL(req.url, "http://localhost").pathname;
    const path = address === "/rax-radio" ? "/ac-radio/" :
      address.replace(/^\/rax-radio\//, "/ac-radio/").replace(/^\/api\/rax-radio-now-playing$/, "/api/ac-radio-now-playing")
        .replace(/^\/api\/radio-(live|captions)\/rax$/, "/api/radio-$1/ac");
    const relay = path.startsWith(livePrefix) ? relays.get(path.slice(livePrefix.length)) : null;
    res.setHeader("Cache-Control", "no-store");
    if (!["GET", "HEAD"].includes(req.method)) {
      res.writeHead(405, { Allow: "GET, HEAD" }).end();
    } else if (clips.has(path)) {
      sendClip(req, res, clips.get(path));
    } else if (relay) {
      relay.listen(req, res);
    } else if (path === "/live.mp3" || path === "/api/radio-live/ac") {
      res.writeHead(200, { "Content-Type": "audio/mpeg", "icy-name": "RAX RADIO" });
      if (req.method === "HEAD") return res.end();
      res.flushHeaders();
      listeners.add(res);
      res.once("close", () => listeners.delete(res));
    } else if (path === "/api/radio-captions/ac") {
      res.writeHead(200, { "Content-Type": "text/event-stream", "X-Accel-Buffering": "no" });
      if (req.method === "HEAD") return res.end();
      res.flushHeaders();
      // (One joining mid-line hears the rest of it.)
      const now = playhead(), song = trackAt(now), pos = now % duration - song.start;
      const cue = song.cues.find((c) => pos >= c.at && pos < c.at + c.ms);
      if (cue && listeners.size) res.write("data: " + JSON.stringify({ text: cue.text, ms: cue.at + cue.ms - pos }) + "\n\n");
      captioners.add(res);
      res.once("close", () => captioners.delete(res));
    } else if (path === "/api/ac-radio-now-playing" || path === "/now-playing") {
      const now = playhead();
      const item = trackAt(now);
      res.writeHead(200, { "Content-Type": "application/json" }).end(JSON.stringify({
        station: "RAX RADIO", title: item.title, artist: item.artist, credits: item.credits,
        elapsed: (now % duration - item.start) / 1000,
        duration: item.duration / 1000, levels: item.levels,
      }));
    } else if (path === "/ac-radio/stream.mjs") {
      res.writeHead(200, { "Content-Type": "text/javascript" })
        .end(readFileSync(here("../../system/public/ac-radio/stream.mjs")));
    } else if (path === "/" || path === "/ac-radio/") {
      res.writeHead(200, { "Content-Type": "text/html; charset=utf-8" }).end(readFileSync(playerPath));
    } else res.writeHead(404).end();
  });
  const port = Number(process.env.AC_RADIO_PORT || 8777);
  server.listen(port, "127.0.0.1", () => {
    for (const relay of relays.values()) void relay.run();
    console.log(`RAX RADIO · http://127.0.0.1:${port}/rax-radio/`);
  });
}

switch (process.argv[2]) {
  case "prepare": await prepare(); break;
  case "serve": serve(); break;
  default: throw new Error("Use station.mjs prepare [playlist.json] or station.mjs serve");
}
