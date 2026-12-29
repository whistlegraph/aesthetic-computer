#!/usr/bin/env node
// onebut-calls.mjs — the announcer of the one-button games (`1buts`): jeffrey's voice (one ElevenLabs take a
// line), chanted onto notes in each set's key with a whistle two octaves up (aesthetivox-chant.py, the rax route),
// and cut together into one reel a set.
//   node pop/bin/onebut-calls.mjs            make the takes still missing, chant them, build every reel
//   node pop/bin/onebut-calls.mjs meadow     one set only
//   node pop/bin/onebut-calls.mjs --hear     also ask Whisper what each chanted line says
// A take is paid for once and kept in pop/out/onebut-calls/takes; chanting and cutting are local and free.
// Writes system/public/aesthetic.computer/lib/onebut/calls-<set>.mp3 and lib/onebut-calls.mjs (the reels' index).
// The index also says when each syllable of a call is sung (`sung`), so a game can light the word as it is heard.
import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url)), repo = join(here, "../..");
const lib = join(repo, "system/public/aesthetic.computer/lib");
const bank = join(repo, "pop/out/onebut-calls");
const args = process.argv.slice(2), hear = args.includes("--hear"), only = args.filter((a) => !a.startsWith("--"));

// A line is what is said, the syllables to find in it, and a note for each. Every set says yay, aww and the
// tally's question from the same three takes, on notes of its own key. A game's `-how` line is what to do, sung
// after its call: more notes, from the five its tune leans on, and held longer (a fourth entry slows the take).
const held = 1.3;
const shared = (yay, aww, tally) => ({ yay: ["yay", ["yay"], [yay]], aww: ["aww", ["aww"], [aww]], tally: ["how'd you do?", ["how'd", "you", "do"], tally] });
const sets = {
  meadow: { // C major
    ringer: ["ring the bell", ["ring", "the", "bell"], ["C4", "D4", "E4"]],
    brim: ["pour the juice", ["pour", "the", "juice"], ["E4", "D4", "C4"]],
    puff: ["puff it up", ["puff", "it", "up"], ["C4", "C4", "E4"]],
    dont: ["don't press", ["don't", "press"], ["E4", "C4"]],
    peek: ["peekaboo", ["peek", "a", "boo"], ["E4", "C4", "E4"]],
    leap: ["hop over", ["hop", "o", "ver"], ["C4", "E4", "D4"]],
    ...shared("E4", "A3", ["E4", "C4", "E4"]),
    // A call added later goes on the end of its reel: a reel still cached from before then keeps every older call in place.
    hoop: ["shoot the hoop", ["shoot", "the", "hoop"], ["C4", "C4", "D4"]],
    "ringer-how": ["ring on four", ["ring", "on", "four"], ["E4", "D4", "G4"], held],
    "brim-how": ["hold to pour", ["hold", "to", "pour"], ["G4", "E4", "C4"], held],
    "puff-how": ["press press press", ["press", "press", "press"], ["C4", "E4", "G4"], held],
    "dont-how": ["do not press", ["do", "not", "press"], ["E4", "D4", "C4"], held],
    "peek-how": ["press when it pops up", ["press", "when", "it", "pops", "up"], ["E4", "D4", "C4", "E4", "G4"], held],
    "leap-how": ["hop the toadstools", ["hop", "the", "toad", "stools"], ["C4", "D4", "G4", "E4"], held],
    "hoop-how": ["hold to wind up", ["hold", "to", "wind", "up"], ["E4", "D4", "E4", "G4"], held],
  },
};
try { Object.assign(sets, JSON.parse(readFileSync(join(here, "onebut-calls.json"), "utf8"))); } catch { /* only the meadow yet */ }

const slug = (text) => text.toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "");
const run = (cmd, argv, opts = {}) => execFileSync(cmd, argv, { cwd: repo, encoding: "utf8", stdio: ["ignore", "pipe", "inherit"], ...opts });
mkdirSync(join(bank, "takes"), { recursive: true });
mkdirSync(join(bank, "chant"), { recursive: true });
mkdirSync(join(lib, "onebut"), { recursive: true });

// 🗣️ So the words read over a tune: no rumble, less mud, more consonant, then pressed forward and held under full scale.
const clear = "highpass=f=120,equalizer=f=280:t=q:w=1:g=-3,equalizer=f=3200:t=q:w=1.1:g=6,equalizer=f=7000:t=q:w=1.5:g=3," +
  "acompressor=threshold=-24dB:ratio=5:attack=4:release=90:makeup=8,alimiter=limit=0.9:level=disabled";
const rate = 44100, gap = 0.18, lead = 0.03, tail = 0.08, slow = 1.08; // The reel: silence between calls, and how far a span reaches past its call.
const reels = {};
for (const [set, lines] of Object.entries(sets)) {
  if (only.length && !only.includes(set)) continue;
  const pcm = [], calls = {}, sung = {};
  let at = gap;
  pcm.push(Buffer.alloc(Math.round(gap * rate) * 2));
  for (const [key, [text, syllables, notes, slower = slow]] of Object.entries(lines)) {
    const take = join(bank, "takes", slug(text));
    if (!existsSync(`${take}.mp3`)) {
      console.log(`take: "${text}"`); // One paid ElevenLabs take.
      run(process.execPath, [join(here, "whistlegraph-take.mjs"), take, text, ...syllables]);
    }
    const chant = join(bank, "chant", `${slug(text)}-${notes.join("").replace(/#/g, "s")}${slower === slow ? "" : "-x" + slower}.wav`);
    if (!existsSync(chant)) {
      const report = run(join(repo, "pop/.venv/bin/python"), ["-W", "ignore", join(here, "aesthetivox-chant.py"), `${take}.mp3`, `${take}.json`, notes.join(","), chant, "--slow", String(slower)]);
      console.log(`${set}/${key}: ${report.trim().split("\n").pop()}`);
    }
    // Trim the silence at both ends (the chant leaves a long room tail), keep a short ring.
    const raw = execFileSync("ffmpeg", ["-loglevel", "error", "-i", chant, "-af",
      "silenceremove=start_periods=1:start_threshold=-45dB,areverse,silenceremove=start_periods=1:start_threshold=-34dB,afade=t=in:d=0.05,areverse," + clear,
      "-ar", String(rate), "-ac", "1", "-f", "s16le", "-"], { maxBuffer: 1 << 26 });
    const seconds = raw.length / 2 / rate;
    calls[key] = [+(at - lead).toFixed(3), +(at + seconds + tail).toFixed(3)];
    // 🎤 When each syllable starts, in seconds from the start of the call's span. The chant slows the take, and the
    // trim above takes the silence off its front. A syllable that opens a word carries the space before it.
    const head = execFileSync("ffmpeg", ["-loglevel", "error", "-i", chant, "-af", "silenceremove=start_periods=1:start_threshold=-45dB",
      "-ar", String(rate), "-ac", "1", "-f", "s16le", "-"], { maxBuffer: 1 << 26 }).length / 2 / rate;
    const cut = +execFileSync("ffprobe", ["-v", "error", "-show_entries", "format=duration", "-of", "csv=p=0", chant], { encoding: "utf8" }) - head;
    let rest = text;
    sung[key] = JSON.parse(readFileSync(`${take}.json`, "utf8")).syllables.map((syl, i) => {
      const space = i > 0 && /^\s/.test(rest);
      rest = rest.trimStart().slice(syl.text.length);
      return [(space ? " " : "") + syl.text, +Math.max(0, lead + syl.from * slower - cut).toFixed(3)];
    });
    pcm.push(raw, Buffer.alloc(Math.round(gap * rate) * 2));
    at += seconds + gap;
    if (hear) {
      const probe = join(bank, "chant", "hear.wav");
      execFileSync("ffmpeg", ["-y", "-loglevel", "error", "-i", chant, "-ar", "16000", "-ac", "1", probe]);
      const heard = run("/opt/homebrew/bin/whisper-cli", ["-m", join(process.env.HOME, "Models/ggml-large-v3-turbo-q5_0.bin"), "-np", "-nt", probe], { stdio: ["ignore", "pipe", "ignore"] });
      console.log(`  ${set}/${key} "${text}" heard as: ${heard.trim()}`);
    }
  }
  const file = join(lib, "onebut", `calls-${set}.mp3`);
  execFileSync("ffmpeg", ["-y", "-loglevel", "error", "-f", "s16le", "-ar", String(rate), "-ac", "1", "-i", "-", "-b:a", "128k", file], { input: Buffer.concat(pcm) });
  // The reel is asked for by its own hash: a call's place is a share of the reel's length, so an index must never meet a reel cached from before it.
  const v = createHash("sha256").update(readFileSync(file)).digest("hex").slice(0, 12);
  reels[set] = { file: `aesthetic.computer/lib/onebut/calls-${set}.mp3?v=${v}`, length: +at.toFixed(3), calls, sung };
  console.log(`${set}: ${Object.keys(calls).length} calls, ${at.toFixed(1)} s → ${file.replace(repo + "/", "")}`);
}

// Keep the reels of sets not made on this run.
const index = join(lib, "onebut-calls.mjs");
try { Object.assign(reels, { ...(await import(index + "?" + Date.now())).reels, ...reels }); } catch { /* first build */ }
writeFileSync(index, `// onebut-calls, 26.12.28
// The announcer: @jeffrey's voice, chanted onto notes (pop/bin/onebut-calls.mjs
// makes the takes and writes this file). Each set of games has one reel of
// calls; a call is its [start, end] in seconds on that reel. \`sung\` is each
// syllable of a call and when it starts, in seconds from the call's start; a
// syllable that opens a word carries the space before it.

export const reels = ${JSON.stringify(reels, (k, v) => (Array.isArray(v) && !v.some((x) => x && typeof x === "object" && !Array.isArray(x)) ? JSON.stringify(v) : v), 2)
  .replace(/"(\[.*\])"/g, (m, row) => JSON.parse(`"${row}"`))};
`);
