#!/usr/bin/env node
// spell-said.mjs — the voice of the spelling games (`spell`): jeffrey's voice saying each letter of the alphabet by
// its name, and each word a round can end on (lib/onebut-spell.mjs `spoken`). One ElevenLabs take a line.
//   node pop/bin/spell-said.mjs            make the takes still missing, build both reels
//   node pop/bin/spell-said.mjs --retake   record again each take Whisper does not hear its letter or word in (paid)
//   node pop/bin/spell-said.mjs --list     only say what would be made
// A take is paid for once and kept in pop/out/spell-said/takes; cutting is local and free.
// Writes system/public/aesthetic.computer/lib/onebut/said-letters.mp3, said-words.mp3 and lib/onebut-said.mjs (their index).
import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";
import { existsSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { elevenLabsKey } from "./elevenlabs-key.mjs";
import { vaultRoot } from "../../marketing/klokkentales/lib/env.mjs";
import { spoken } from "../../system/public/aesthetic.computer/lib/spell-words.mjs";

const here = dirname(fileURLToPath(import.meta.url)), repo = join(here, "../..");
const lib = join(repo, "system/public/aesthetic.computer/lib");
const bank = join(repo, "pop/out/spell-said/takes");
const args = process.argv.slice(2), retake = args.includes("--retake"), list = args.includes("--list");

// 🔤 A letter is asked for by a spelling of its name, which a voice reads more surely than the bare letter. Beside
// it is what Whisper may write for that name: the judge takes any of them.
const names = {
  a: ["A", "a ay eh hey"], b: ["bee", "b be"], c: ["see", "c sea"], d: ["dee", "d de"], e: ["ee", "e he"], f: ["eff", "f ef"],
  g: ["jee", "g gee ji"], h: ["aitch", "h age each"], i: ["eye", "i ai"], j: ["jay", "j"], k: ["kay", "k okay"], l: ["ell", "l el elle"],
  m: ["em", "m um"], n: ["en", "n and an"], o: ["oh", "o"], p: ["pee", "p pea"], q: ["cue", "q queue"], r: ["are", "r ar"],
  s: ["ess", "s es"], t: ["tee", "t tea"], u: ["you", "u"], v: ["vee", "v ve"], w: ["double you", "w double-u doubleu"], x: ["ex", "x"],
  y: ["why", "y"], z: ["zee", "z"],
};
// Words Whisper may write another way and still have heard right.
const same = { sun: "son", bee: "be b", ant: "aunt", nose: "knows", bear: "bare", ring: "wring", bell: "belle", heart: "hart", bread: "bred",
  horse: "hoarse", whale: "wail", would: "wood", which: "witch", jam: "jamb", key: "quay", seed: "cede", wave: "waive", owl: "al", hen: "han" };
const lines = [
  ...Object.entries(names).map(([key, [text, also]]) => ({ reel: "letters", key, text, heard: [text, ...also.split(" ")], say: "[the name of one letter of the alphabet, said once, bright and clear]" })),
  ...[...new Set(spoken)].map((key) => ({ reel: "words", key, text: key, heard: [key, ...(same[key] || "").split(" ").filter(Boolean)], say: "[one word, said once, bright and clear, as a spelling bee announcer]" })),
];
if (list) {
  console.log(`${lines.length} takes: ${lines.map((line) => line.key).join(" ")}`);
  process.exit(0);
}

const jeffrey = JSON.parse(readFileSync(join(vaultRoot, "voice/jeffrey-phonemes/library.json"), "utf8"));
const settings = { stability: 0.45, similarity_boost: 0.9, style: 0.4, use_speaker_boost: true, speed: 1 };
const take = (line) => join(bank, line.reel, `${line.key}.mp3`);
let billed = 0;
async function record() {
  for (const line of lines) {
    mkdirSync(join(bank, line.reel), { recursive: true });
    if (existsSync(take(line))) continue;
    const body = { text: `${line.say} ${line.text}.`, model_id: "eleven_v4", voice_settings: settings };
    const ask = () => fetch(`https://api.elevenlabs.io/v1/text-to-speech/${jeffrey.voice_id}?output_format=mp3_44100_128`, {
      method: "POST", headers: { "xi-api-key": elevenLabsKey(), "content-type": "application/json" }, body: JSON.stringify(body) });
    const res = await ask().catch(() => ask()); // A line left open through Whisper's sitting has gone stale: ask once more.
    if (!res.ok) { console.error(`REFUSED "${line.key}": ${res.status} ${(await res.text()).slice(0, 300)}`); process.exit(1); }
    writeFileSync(take(line), Buffer.from(await res.arrayBuffer()));
    billed += body.text.length;
    console.log(`take: ${line.reel} "${line.key}"`);
  }
}

// ✂️ Whisper is the judge, asked once a take and its answer kept beside it. A take that says its line over and over
// is cut at the rest after the first; one that says anything else is odd, to record again.
const rate = 44100, gap = 0.15, lead = 0.02, tail = 0.05; // Both ends are cut late: an f opens a word as quietly as it closes one.
const trim = "silenceremove=start_periods=1:start_threshold=-52dB,areverse,silenceremove=start_periods=1:start_threshold=-50dB,areverse";
const cut = (file) => execFileSync("ffmpeg", ["-loglevel", "error", "-i", file, "-af", trim, "-ar", String(rate), "-ac", "1", "-f", "s16le", "-"], { maxBuffer: 1 << 26 });
const plain = (text) => text.toLowerCase().replace(/[^a-z]+/g, " ").trim();
function listen() {
  const fresh = lines.filter((line) => !existsSync(take(line).replace(/mp3$/, "heard")));
  if (!fresh.length) return;
  const probes = fresh.map((line, i) => {
    const probe = join(bank, `hear-${i}.wav`); // A beat of quiet on both sides: Whisper hears nothing in a clip that is all word.
    execFileSync("ffmpeg", ["-y", "-loglevel", "error", "-f", "s16le", "-ar", String(rate), "-ac", "1", "-i", "-", "-af", "adelay=500,apad=pad_dur=0.7", "-ar", "16000", probe], { input: cut(take(line)) });
    return probe;
  });
  for (let i = 0; i < probes.length; i += 40) {
    execFileSync("/opt/homebrew/bin/whisper-cli", ["-m", join(process.env.HOME, "Models/ggml-large-v3-turbo-q5_0.bin"), "-np", "-nt", "-otxt", ...probes.slice(i, i + 40)], { stdio: "ignore", maxBuffer: 1 << 26 });
  }
  fresh.forEach((line, i) => {
    writeFileSync(take(line).replace(/mp3$/, "heard"), readFileSync(`${probes[i]}.txt`, "utf8").trim());
    for (const file of [probes[i], `${probes[i]}.txt`]) rmSync(file, { force: true });
  });
}
function once(line) {
  const raw = cut(take(line)), heard = readFileSync(take(line).replace(/mp3$/, "heard"), "utf8"), got = plain(heard);
  const ok = (text) => line.heard.some((way) => plain(way) === text);
  if (ok(got)) return { raw, heard };
  const each = got.split(" "), size = plain(line.heard.find((way) => got.startsWith(plain(way) + " ")) || "").split(" ").length;
  const times = each.length / size, again = times >= 2 && Number.isInteger(times) && each.every((part, i) => part === each[i % size]) && ok(each.slice(0, size).join(" "));
  if (!again) return { raw, heard, odd: true };
  // Said over and over: keep the first. The rests between sayings are the long ones (a p or a t stops a word for a
  // moment too), so the cut is at the first rest that is most of the length of the longest.
  const pcm = new Int16Array(raw.buffer, raw.byteOffset, raw.length >> 1), hop = rate / 100, frames = Math.floor(pcm.length / hop);
  const loud = Array.from({ length: frames }, (_, f) => Math.hypot(...pcm.subarray(f * hop, (f + 1) * hop)) / Math.sqrt(hop));
  const floor = Math.max(...loud) * 0.04, rests = [];
  for (let f = 8, from = -1; f <= frames; f++) {
    if (f < frames && loud[f] < floor) { if (from < 0) from = f; continue; }
    if (from >= 0 && f < frames) rests.push([from, f - from]); // One that runs to the end is the take's own tail.
    from = -1;
  }
  const longest = Math.max(0, ...rests.map(([, long]) => long)), first = rests.find(([, long]) => long >= 8 && long >= longest * 0.6);
  return first ? { raw: raw.subarray(0, (first[0] + 5) * hop * 2), heard } : { raw, heard, odd: true };
}

await record();
listen();
const odd = () => lines.filter((line) => once(line).odd);
for (let round = 0; retake && round < 2; round++) {
  const again = odd();
  if (!again.length) break;
  for (const line of again) for (const end of ["mp3", "heard"]) rmSync(take(line).replace(/mp3$/, end), { force: true });
  await record();
  listen();
}
if (billed) console.log(`${billed} characters billed`);
for (const line of odd()) console.log(`✗ odd take: ${line.reel} "${line.key}", heard as: ${once(line).heard}`);

// 🎚️ Said in front of the band: the lows off, the consonants forward, pressed, and each line brought to one loudness.
const mix = "afade=t=in:d=0.008,areverse,afade=t=in:d=0.07,areverse," +
  "highpass=f=140,equalizer=f=3200:t=q:w=1.2:g=5,acompressor=threshold=-22dB:ratio=5:attack=3:release=80:makeup=6," +
  "loudnorm=I=-15:TP=-2:LRA=7,alimiter=limit=0.9:level=disabled";
mkdirSync(join(lib, "onebut"), { recursive: true });
const reels = {};
for (const reel of ["letters", "words"]) {
  const pcm = [Buffer.alloc(Math.round(gap * rate) * 2)], spans = {};
  let at = gap;
  for (const line of lines.filter((each) => each.reel === reel)) {
    const raw = execFileSync("ffmpeg", ["-loglevel", "error", "-f", "s16le", "-ar", String(rate), "-ac", "1", "-i", "-", "-af", mix, "-ar", String(rate), "-ac", "1", "-f", "s16le", "-"], { input: once(line).raw, maxBuffer: 1 << 26 });
    const seconds = raw.length / 2 / rate;
    spans[line.key] = [+(at - lead).toFixed(3), +(at + seconds + tail).toFixed(3)];
    pcm.push(raw, Buffer.alloc(Math.round(gap * rate) * 2));
    at += seconds + gap;
  }
  const file = join(lib, "onebut", `said-${reel}.mp3`);
  execFileSync("ffmpeg", ["-y", "-loglevel", "error", "-f", "s16le", "-ar", String(rate), "-ac", "1", "-i", "-", "-b:a", "80k", file], { input: Buffer.concat(pcm) });
  // Asked for by its own hash, as the calls are: a line's place is a share of the reel's length.
  const v = createHash("sha256").update(readFileSync(file)).digest("hex").slice(0, 12);
  reels[reel] = { file: `aesthetic.computer/lib/onebut/said-${reel}.mp3?v=${v}`, length: +at.toFixed(3), lines: spans };
  console.log(`${reel}: ${Object.keys(spans).length} lines, ${at.toFixed(1)} s`);
}

writeFileSync(join(lib, "onebut-said.mjs"), `// onebut-said, 26.12.28
// What the spelling games say: @jeffrey's voice, each letter by its name and
// each word a round can end on (pop/bin/spell-said.mjs makes the takes and
// writes this file). A line is its [start, end] in seconds on its reel.

export const said = ${JSON.stringify(reels, (k, v) => (Array.isArray(v) ? JSON.stringify(v) : v), 2).replace(/"(\[[\d.,]*\])"/g, "$1")};
`);
