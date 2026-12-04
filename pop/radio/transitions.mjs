// Prepare only the short overlaps. The song bodies stay in their original MP3s.
import { spawnSync } from "node:child_process";
import { createHash, randomUUID } from "node:crypto";
import { readFileSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { indexAudio } from "./frames.mjs";
import { measureMP3, stationGain } from "./loudness.mjs";

const rate = 44100;
const defaults = { fade: 2, duckDb: -7, bassDb: -7, midDb: -6, voiceDb: 0, bedStart: 12 };
const ranges = { fade: [.25, 6], duckDb: [-24, 0], bassDb: [-24, 0], midDb: [-18, 0], voiceDb: [-12, 6], bedStart: [0, 300] };
const amp = db => 10 ** (db / 20);
const clamp = n => Math.max(0, Math.min(1, n));
const smooth = t => { t = clamp(t); return t * t * (3 - 2 * t); };
function mixSettings(mix = {}) {
  const settings = { ...defaults, ...mix };
  for (const [key, n] of Object.entries(settings)) {
    if (!ranges[key] || !Number.isFinite(n) || n < ranges[key][0] || n > ranges[key][1]) {
      throw Error("Invalid radio mix setting: " + key);
    }
  }
  return settings;
}
function run(tool, args, input) {
  const result = spawnSync(tool, args, { input, maxBuffer: 32 * 1024 * 1024 });
  if (result.error || result.status !== 0) throw result.error || Error(tool + ": " + result.stderr.toString());
  return result.stdout;
}
function decode(item, start, count) {
  // Bound the decode by original MPEG frames. No whole-song PCM or transcoding.
  const data = run("mpg123", ["-q", "-s", "--no-gapless", "--stereo", "-r", String(rate), "-e", "s16",
    "-k", String(start), "-n", String(count), item.path]);
  return new Int16Array(data.buffer, data.byteOffset, data.length / 2);
}
export function encode(pcm) {
  return run("lame", ["--silent", "-r", "-s", "44.1", "--bitwidth", "16", "--little-endian",
    "-m", "s", "-b", "192", "--nores", "--noreplaygain", "-", "-"], Buffer.from(pcm.buffer, pcm.byteOffset, pcm.byteLength));
}
function save(cache, filename, bytes) {
  const target = join(cache, filename), temporary = target + "." + randomUUID();
  writeFileSync(temporary, bytes);
  renameSync(temporary, target);
}
function makeLink(previous, current, dj, settings, preview) {
  const fade = settings.fade;
  const voice = dj ? decode(dj, 0, dj.count) : new Int16Array();
  const voiceEnd = voice.length / (2 * rate) + .24;
  const transition = dj ? voiceEnd + fade : fade;
  const tail = decode(previous, previous.count - previous.tail, previous.tail);
  // A DJ link starts over a musical phrase, then drops onto the sung track's downbeat.
  const bedStart = Math.min(Math.round(settings.bedStart * 1000 / current.frameMs), Math.floor(current.count / 2));
  const bed = dj ? decode(current, bedStart, Math.ceil(transition * 1000 / current.frameMs) + 2) : new Int16Array();
  const intro = decode(current, 0, current.head + (preview ? Math.ceil(12 * 1000 / current.frameMs) : 0));
  const duration = preview ? 12 : transition;
  const pcm = new Int16Array(Math.round(duration * rate) * 2);
  const low = [0, 0], upper = [0, 0];
  const lowCoeff = 1 - Math.exp(-2 * Math.PI * 220 / rate);
  const upperCoeff = 1 - Math.exp(-2 * Math.PI * 2900 / rate);
  const voiceGain = amp(settings.voiceDb), duck = amp(settings.duckDb);
  const bassCut = amp(settings.bassDb) - 1, midCut = amp(settings.midDb) - 1;
  for (let i = 0; i < pcm.length; i += 2) {
    const t = i / (2 * rate);
    const move = smooth(t / fade);
    const introTime = dj ? t - voiceEnd : t;
    const enter = smooth(introTime / fade);
    const voiceWindow = dj ? 1 - smooth((t - voiceEnd) / fade) : 0;
    const outgoing = Math.cos(move * Math.PI / 2);
    const incoming = Math.sin(enter * Math.PI / 2);
    // The music stays present under the voice, with the middle register cleared.
    const body = Math.sin(move * Math.PI / 2) * Math.cos(enter * Math.PI / 2);
    // Music begins with the first spoken phrase even when the previous master ends in silence.
    const bedGain = dj ? Math.max(.6 * (1 - enter), body) : 0;
    const head = Math.round(introTime * rate) * 2;
    const speech = i - Math.round(.24 * rate) * 2;
    const cut = dj ? voiceWindow : Math.sin(move * Math.PI);
    for (let ch = 0; ch < 2; ch++) {
      const music = (tail[i + ch] || 0) * outgoing + (bed[i + ch] || 0) * bedGain +
        (head >= 0 ? intro[head + ch] || 0 : 0) * incoming;
      low[ch] += lowCoeff * (music - low[ch]);
      upper[ch] += upperCoeff * (music - upper[ch]);
      const tone = music + cut * (bassCut * low[ch] + midCut * (upper[ch] - low[ch]));
      const spoken = speech >= 0 ? voice[speech + ch] || 0 : 0;
      const mixed = tone * (1 + voiceWindow * (duck - 1)) + spoken * voiceGain;
      const endFade = preview ? smooth((duration - t) / .45) : 1;
      pcm[i + ch] = Math.max(-32767, Math.min(32767, mixed * endFade));
    }
  }
  return pcm;
}

const mp3Name = data => createHash("sha256").update(data).digest("hex").slice(0, 24) + ".mp3";
// Render the measured correction onto the short overlap only. Five ms of
// lookahead catches syllables and transients; the release avoids pumping.
function levelPCM(pcm, gainDb, ceilingDb) {
  const mastered = new Int16Array(pcm.length), block = 2 * Math.round(.005 * rate);
  const maxima = new Float64Array(Math.ceil(pcm.length / block) + 1);
  for (let i = 0; i < pcm.length; i++) {
    const n = Math.floor(i / block);
    maxima[n] = Math.max(maxima[n], Math.abs(pcm[i]));
  }
  const ceiling = 32767 * amp(ceilingDb), gain = amp(gainDb);
  const release = 1 - Math.exp(-1 / (.08 * rate));
  let limit = 1;
  for (let n = 0; n < maxima.length - 1; n++) {
    const peak = Math.max(maxima[n], maxima[n + 1]);
    const needed = Math.min(1, ceiling / Math.max(1, peak * Math.max(1, gain)));
    for (let i = n * block; i < Math.min((n + 1) * block, pcm.length); i += 2) {
      limit = Math.min(needed, limit + release * (1 - limit));
      const edge = smooth(Math.min(i, pcm.length - i) / (2 * rate * .06));
      const scale = (1 + edge * (gain - 1)) * limit;
      mastered[i] = Math.round(pcm[i] * scale);
      mastered[i + 1] = Math.round(pcm[i + 1] * scale);
    }
  }
  return mastered;
}
async function finishLink(pcm, cache) {
  const path = join(cache, "link-" + randomUUID() + ".mp3");
  let gain = 0, ceiling = -2.1;
  try {
    for (let pass = 0; pass < 5; pass++) {
      const encoded = encode(levelPCM(pcm, gain, ceiling));
      writeFileSync(path, encoded);
      const measured = await measureMP3(path);
      const change = -19 - measured.lufs;
      if (Math.abs(change) <= .25 && measured.truePeakDb <= -1.5 || pass === 4) {
        if (measured.truePeakDb > -1.45) throw Error("DJ link exceeded peak ceiling");
        const file = mp3Name(encoded);
        renameSync(path, join(cache, file));
        return { file, levels: { lufs: +measured.lufs.toFixed(2), truePeakDb: +measured.truePeakDb.toFixed(2) } };
      }
      gain = Math.max(-12, Math.min(12, gain + change));
      ceiling -= Math.max(0, measured.truePeakDb + 1.6);
    }
  } finally { rmSync(path, { force: true }); }
}
async function normalize(cache, file) {
  const path = join(cache, file), raw = readFileSync(path);
  const original = await measureMP3(path);
  const edit = stationGain(raw, indexAudio(raw).offsets, original);
  if (edit.gainDb) {
    file = mp3Name(edit.data);
    save(cache, file, edit.data);
  }
  const measured = edit.gainDb ? await measureMP3(join(cache, file)) : original;
  if (measured.truePeakDb > -1.45) throw Error("Station peak exceeds ceiling: " + file);
  const levels = { lufs: +measured.lufs.toFixed(2), truePeakDb: +measured.truePeakDb.toFixed(2) };
  return { file, levels };
}
export async function prepareTransitions(items, cache) {
  const media = [];
  for (const item of items) {
    const master = await normalize(cache, item.file);
    const path = join(cache, master.file);
    const { offsets, frameMs } = indexAudio(readFileSync(path));
    media.push({ ...item, ...master, path, count: offsets.length - 1, frameMs });
  }
  const tracks = media.filter(item => !item.dj);
  if (!tracks.length) return items.map((item, i) => ({ ...item, file: media[i].file, levels: media[i].levels }));
  for (let i = 0; i < tracks.length; i++) {
    const track = tracks[i], previous = tracks[(i + tracks.length - 1) % tracks.length];
    track.settings = mixSettings(track.mix);
    track.head = Math.ceil(track.settings.fade * 1000 / track.frameMs);
    previous.tail = Math.ceil(track.settings.fade * 1000 / previous.frameMs);
  }
  const program = [];
  let firstDJ = true;
  for (let i = 0; i < media.length; i++) {
    const track = media[i];
    if (track.dj) {
      // Preserve additional consecutive announcements in their original order.
      if (media[(i + 1) % media.length].dj) program.push({ ...items[i], file: track.file, levels: track.levels });
      continue;
    }
    if (track.head + track.tail >= track.count) throw Error("Transition exceeds track length: " + track.title);
    const previous = tracks[(tracks.indexOf(track) + tracks.length - 1) % tracks.length];
    const before = media[(i + media.length - 1) % media.length];
    const dj = before.dj ? before : null;
    const master = await finishLink(makeLink(previous, track, dj, track.settings, false), cache);
    const credits = [dj && [dj.host && "DJ: " + dj.host + ".", "Station voice: Jeffrey (synthesized)."].filter(Boolean).join(" "), previous.credits, track.credits]
      .filter((credit, i, all) => credit && all.indexOf(credit) === i).join(" ");
    const link = { title: dj ? (dj.host || "Jeffrey") + " → " + track.title : previous.title + " → " + track.title,
      artist: track.artist, credits, ...master, transition: true };
    if (dj) {
      link.dj = dj.dj;
      link.voiceMs = Math.round(dj.count * dj.frameMs); // (station.mjs lays the line's subtitles over this)
      if (firstDJ) {
        const demoMaster = await finishLink(makeLink(previous, track, dj, track.settings, true), cache);
        link.demoFile = demoMaster.file;
        link.demoLevels = demoMaster.levels;
        link.voiceLevels = dj.levels;
        link.voiceFile = dj.file;
        firstDJ = false;
      }
    }
    program.push(link, { ...items[i], file: track.file, levels: track.levels, fromFrame: track.head, toFrame: track.count - track.tail });
  }
  return program;
}
