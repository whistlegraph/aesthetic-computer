import { spawnSync } from "node:child_process";
import { createHash, randomUUID } from "node:crypto";
import { createWriteStream, existsSync, mkdirSync, readFileSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { pipeline } from "node:stream/promises";
import { fileURLToPath } from "node:url";
import { indexAudio } from "./frames.mjs";
import { nelaMaster, nelaTracks } from "./nela.mjs";
import { prepareTransitions } from "./transitions.mjs";

const here = path => fileURLToPath(new URL(path, import.meta.url));

// Keep the live desk's directions identical so existing voice recordings hit the cache.
const moods = {
  shout: { tag: "[shouting excitedly]", upper: true, direction: ["--style", "1", "--stability", "0", "--similarity", "0.9", "--speed", "1.06"] },
  whisper: { tag: "[whispering, close to the mic]", direction: ["--style", "0.6", "--stability", "0.3", "--similarity", "0.9", "--speed", "0.95"] },
  bored: { tag: "[bored, flat, a little sigh]", direction: ["--style", "0.3", "--stability", "0.65", "--similarity", "0.9", "--speed", "0.9"] },
};

export async function buildProgram(playlist, { fetchImpl = fetch, openDesk } = {}) {
  const catalog = JSON.parse(readFileSync(here("../../system/public/pop.aesthetic.computer/releases/catalog.json"), "utf8"));
  if (!Array.isArray(playlist) || !playlist.length) throw new Error("Playlist is empty");
  const demos = existsSync(here("./demos.json")) ? JSON.parse(readFileSync(here("./demos.json"), "utf8")) : {};
  function releaseItem({ track, dj, mix, delivery = "shout", demo, source, title, artist, credits }) {
    if ([track, dj, demo, source].filter(value => value !== undefined).length !== 1)
      throw Error("Expected one radio source per playlist entry");
    if (source !== undefined) {
      const url = new URL(source);
      if (url.protocol !== "https:" || url.origin !== "https://assets.aesthetic.computer" || url.username || url.password ||
          !title || !artist || !credits) throw Error("Invalid guest track: " + title);
      return { title, artist, credits, url: url.href, mix };
    }
    if (typeof dj === "string" && dj.trim()) {
      if (!Object.hasOwn(moods, delivery)) throw Error("Unknown DJ delivery: " + delivery);
      return { title: "Jeffrey · Station ID", dj, delivery };
    }
    // Demos can use a local preview before they enter the public release catalog.
    if (demo) {
      const d = demos[demo];
      if (!d?.audio || !d.title) throw new Error(`Invalid demo entry: ${demo}`);
      const url = /^https?:/.test(d.audio) ? d.audio : here("../../" + d.audio);
      const status = (d.status || "work in progress") + (d.version ? ", v" + d.version : "");
      return { title: `${d.title} (${status})`, url, artist: d.artist, credits: d.credits, mix, demo: true };
    }
    const release = catalog.tracks.find((entry) => entry.slug === track);
    if (!release?.audio || dj !== undefined) throw new Error(`Invalid playlist entry: ${track}`);
    return { title: release.title, url: release.audio, artist: release.artist, credits: release.credits, mix };
  }
  const program = [], scores = new Map();
  let announce;
  for (const row of playlist) {
    if (row.nela !== undefined) {
      for (const { intro, item } of await nelaTracks(row, fetchImpl)) program.push(intro, item);
      continue;
    }
    if (row.clock === undefined && !row.aesel) {
      program.push(releaseItem(row));
      continue;
    }
    const { openRadioDesk, resolveClock } = await import("./dj.mjs");
    let item, facts, credit;
    if (row.clock !== undefined) {
      if (Object.keys(row).some(k => !["clock", "mix"].includes(k))) throw Error("Invalid clock playlist entry");
      const clock = await resolveClock(row.clock, fetchImpl);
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
    announce ||= await (openDesk || openRadioDesk)();
    program.push(await announce({ facts, credit }), item);
  }
  return { program, scores };
}

// M4A may need to seek. Keep the original on disk only during conversion.
async function convert(response, cache, item, sha256) {
  const { title } = item;
  const source = join(cache, randomUUID() + ".source");
  const output = source + ".mp3";
  try {
    const digest = createHash("sha256");
    await pipeline(response.body, async function* (body) {
      let bytes = 0;
      for await (const chunk of body) {
        bytes += chunk.length;
        if (bytes > 256 * 1024 * 1024) throw Error("Radio source exceeds 256 MiB: " + title);
        digest.update(chunk);
        yield chunk;
      }
    }, createWriteStream(source));
    if (sha256 && digest.digest("hex") !== sha256) throw Error("NELA master checksum mismatch: " + title);
    const args = input => ["-v", "error", "-xerror", "-protocol_whitelist", "file",
      "-format_whitelist", "flac,wav,aiff,mov,mp3,ogg,aac", "-i", input, "-map", "0:a:0", "-map_metadata", "-1",
      "-ar", "44100", "-ac", "2", "-c:a", "libmp3lame", "-b:a", "192k", "-reservoir", "0", "-write_xing", "0"];
    let job = spawnSync("ffmpeg", ["-nostdin", ...args(source), output], { stdio: "inherit" });
    // A guarded Mac can hand public masters to a fleet worker. Keep private demos local.
    if (job.status === 75 && !item.demo) {
      job = spawnSync("ac-render", ["--input", "src=" + source, "--output", output, "--",
        ...args("@input:src"), "@output"], { stdio: "inherit" });
    }
    if (job.status !== 0) throw job.error || Error("Encoding failed: " + title);
    return readFileSync(output);
  } finally {
    rmSync(source, { force: true });
    rmSync(output, { force: true });
  }
}

export async function cacheAudio({ program, scores }, cache, fetchImpl = fetch) {
  mkdirSync(cache, { recursive: true });
  // Check music before paying for any new spoken links. Keep broadcast order intact.
  for (const item of [...program.filter(item => !item.dj), ...program.filter(item => item.dj)]) {
    const master = item.nela && await nelaMaster(item.nela, fetchImpl);
    // The v4 model interprets inline performance tags. Repeat the direction
    // per phrase so the track announcement keeps the energy of the call sign.
    const mood = item.dj && moods[item.delivery];
    const spoken = mood && (item.dj.match(/[^.!?]+[.!?]*/g) || [])
      .map(line => mood.tag + " " + (mood.upper ? line.trim().toUpperCase() : line.trim())).join(" ");
    if (item.dj && !spoken) throw Error("Invalid radio announcement");
    const direction = mood?.direction;
    const seed = master ? JSON.stringify(["nela-1", master.sha256 || item.nela]) :
      mood ? JSON.stringify([spoken, direction]) : item.audioKey || item.url;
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
    } else if (!master && !/^https?:/.test(item.url)) {
      data = readFileSync(item.url);
    } else {
      const response = await fetchImpl(master?.url || item.url, {
        signal: AbortSignal.timeout(180000), redirect: master ? "error" : "follow",
      });
      if (!response.ok) throw new Error(`HTTP ${response.status} fetching ${item.title}`);
      data = master || !new URL(item.url).pathname.toLowerCase().endsWith(".mp3")
        ? await convert(response, cache, item, master?.sha256)
        : Buffer.from(await response.arrayBuffer());
    }
    indexAudio(data);
    const tmp = target + "." + randomUUID();
    writeFileSync(tmp, data);
    renameSync(tmp, target);
  }
}

export async function prepare(cache, playlistPath = here("./playlist.json")) {
  const playlist = JSON.parse(readFileSync(playlistPath, "utf8"));
  const plan = await buildProgram(playlist);
  await cacheAudio(plan, cache);
  const prepared = await prepareTransitions(plan.program, cache);
  const manifest = join(cache, "program.json");
  const temporary = manifest + "." + randomUUID();
  writeFileSync(temporary, JSON.stringify(prepared));
  renameSync(temporary, manifest);
  console.log(`Prepared ${prepared.length} items in ${cache}`);
}
