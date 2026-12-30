#!/usr/bin/env node
// onebut-adlibs.mjs — the ad-libs of the one-button games (`1buts`): what a game tells the player to do, called out
// in the mix as the words come up, in two voices to hear against each other. `jeffrey` is his own voice; `prutti`
// is Pruttivox, the consented synthetic voice of @prutti (every render of it is written to the vault's Pruttivox log).
//   node pop/bin/onebut-adlibs.mjs            make the takes still missing, build every reel
//   node pop/bin/onebut-adlibs.mjs --retake   record again each take Whisper does not hear its words in (paid)
//   node pop/bin/onebut-adlibs.mjs --list     only say what would be made
// A take is paid for once (ElevenLabs) and kept in pop/out/onebut-adlibs/takes; cutting is local and free.
// Writes system/public/aesthetic.computer/lib/onebut/adlibs-<voice>-<set>.mp3 and lib/onebut-adlibs.mjs (their index).
import { execFileSync } from "node:child_process";
import { createHash } from "node:crypto";
import { appendFileSync, existsSync, mkdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { elevenLabsKey } from "./elevenlabs-key.mjs";
import { klokkentalesVault, loadKlokkentalesEnv, vaultRoot } from "../../marketing/klokkentales/lib/env.mjs";

const here = dirname(fileURLToPath(import.meta.url)), repo = join(here, "../..");
const lib = join(repo, "system/public/aesthetic.computer/lib");
const bank = join(repo, "pop/out/onebut-adlibs/takes");
const args = process.argv.slice(2), retake = args.includes("--retake"), list = args.includes("--list");

// A set's ad-libs: the words exactly as a game shows them (its key in the index). `shown => said` gives the voice
// other words where the screen's own would not be read aloud well. The tally's counts are with the meadow's, and
// every set carries them.
const counts = ["0 won", "1 won", "2 won", "3 won", "4 won", "5 won", "6 won", "7 won"];
const say = {
  "0 won": "zero won", "1 won": "one won!", "2 won": "two won!", "3 won": "three won!", "4 won": "four won!",
  "5 won": "five won!", "6 won": "six won!", "7 won": "seven won!",
  "1 more": "one more", "2 more": "two more", "3 more": "three more", "4 more": "four more",
  "charge all 3": "charge all three", "charge all 4": "charge all four", "charge all 5": "charge all five",
  "tap: step  hold: hop": "tap to step, hold to hop", "let go: hop!": "let go, hop!", "let go: candy!": "let go, candy!",
  "shh...": "shhh", "shh... do not press": "shhh, do not press", "shh... stay still": "shhh, stay still",
};
const sets = {
  meadow: ["ring on four", "one", "two", "three", "ring!", "hold to pour", "a little more", "let go at the marks",
    "puff it up", "press press press", "shh... do not press", "wait for it...", "press when it pops up",
    "hop the toadstools", "hold to wind up", "hold, then let go", "let go!"],
  sea: ["drop the pearl", "one more pearl", "into the clam", "hold to float", "hold to float up", "let go to sink", "almost there",
    "hold, let go on the wave", "fill up...", "wait for the wave", "let go!", "on the wave!", "whee!", "again!",
    "catch the starfish", "press to switch sides", "hold to sneak", "shh... stay still"],
  space: ["stay in the beam", "tap to hover", "back in the beam!", "charge all 3", "charge all 4", "charge all 5",
    "1 more", "2 more", "3 more", "4 more", "now stop!", "remember the rocks", "ready...", "left", "right", "dodge from memory",
    "catch the comet", "press and hold!", "one", "two", "hold...", "let go!", "wait for the next", "a long one!",
    "get both stars", "tap to turn around", "turn around!"],
  spooky: ["hop the creaky boards", "tap: step  hold: hop", "careful...", "let go: hop!", "shh...", "echo the owl", "listen...", "knock it back!",
    "wait for it...", "drop the one on the sign", "land softly", "hold to slow the fall", "hold to slow down!", "slowing...", "gently...", "too fast!",
    "hold to duck the light", "hold to duck!", "stay down...", "let go: candy!", "catch the candy"],
  tale: ["wake up", "hold to raise the sun", "let go in the window", "once more", "catch the stones", "press as it lands",
    "walk on the beat", "ready", "go", "brace for the wind", "here it comes", "hold!", "let go",
    "stop the sun", "not yet...", "press as it touches"],
  railrax: ["tap as they pass", "1 more", "2 more", "3 more", "4 more", "zap the targets", "not the hearts", "hold!", "let go",
    "tap at the top", "tap tap tap", "faster!"],
  spell: ["read it", "fill the gap", "spell it", "tap in order", "careful...", "one too many", "pop the extra letter",
    "spelled right?", "tap the right one", "catch the word", "tap its letters"],
};
for (const set of Object.keys(sets)) sets[set].push(...counts);
const said = (shown) => say[shown] || shown.replace(/\.\.\./g, "");
const slug = (text) => text.toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "");

// 🎤 The two voices. Both are told the same thing in the same model, so only the voice differs.
const jeffrey = JSON.parse(readFileSync(join(vaultRoot, "voice/jeffrey-phonemes/library.json"), "utf8"));
const receipt = join(klokkentalesVault, "voices", "prutti", "voice.json");
const pruttiId = loadKlokkentalesEnv().PRUTTI_ELEVENLABS_VOICE_ID || (existsSync(receipt) ? JSON.parse(readFileSync(receipt, "utf8")).voiceId : null);
const pruttiLog = join(klokkentalesVault, "pruttivox", "log.jsonl");
const hype = { stability: 0.3, similarity_boost: 0.9, style: 0.6, use_speaker_boost: true, speed: 1.05 };
const voices = { prutti: { id: pruttiId, settings: hype }, jeffrey: { id: jeffrey.voice_id, settings: hype } };
const direction = "[one quick shout over the music, playful and bright, said only once]";

const texts = [...new Set(Object.values(sets).flat().map(said))];
if (list) {
  console.log(`${texts.length} ad-libs in ${Object.keys(voices).length} voices:`);
  for (const text of texts) console.log(`  ${text}`);
  process.exit(0);
}

let billed = 0;
async function record() {
  for (const [voice, { id, settings }] of Object.entries(voices)) {
    if (!id) throw new Error(`no voice id for ${voice}`);
    mkdirSync(join(bank, voice), { recursive: true });
    for (const text of texts) {
      const take = join(bank, voice, `${slug(text)}.mp3`);
      if (existsSync(take)) continue;
      const body = { text: `${direction} ${text}`, model_id: "eleven_v4", voice_settings: settings };
      const res = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${id}?output_format=mp3_44100_128`, {
        method: "POST", headers: { "xi-api-key": elevenLabsKey(), "content-type": "application/json" }, body: JSON.stringify(body) });
      if (!res.ok) { console.error(`REFUSED ${voice} "${text}": ${res.status} ${(await res.text()).slice(0, 300)}`); process.exit(1); }
      writeFileSync(take, Buffer.from(await res.arrayBuffer()));
      billed += body.text.length;
      if (voice === "prutti") appendFileSync(pruttiLog, JSON.stringify({ slug: `1buts-adlib-${slug(text)}`, text: body.text, from: "@jeffrey", published: true,
        use: "1buts one-button games: instruction ad-lib (synthetic voice, credited as Pruttivox)", at: new Date().toISOString() }) + "\n");
      console.log(`take: ${voice} "${text}"`);
    }
  }
}

// ✂️ A voice asked for an ad-lib likes to say it twice, or to start it twice. Whisper is the judge (asked once a
// take, its answer kept beside it): the words said once are kept whole, said twice are cut at the rest between the
// two, a false start is cut off at the rest after it, and anything else is an odd take, to record again.
const rate = 44100, gap = 0.2, lead = 0.02, tail = 0.06;
const trim = "silenceremove=start_periods=1:start_threshold=-42dB,areverse,silenceremove=start_periods=1:start_threshold=-38dB,areverse";
const words = (text) => text.toLowerCase().replace(/[^a-z0-9]+/g, " ").replace(/\bsh+( sh+)*\b/g, "shh").trim().split(" ").filter(Boolean); // A long shh is heard as two.
const cut = (take) => execFileSync("ffmpeg", ["-loglevel", "error", "-i", take, "-af", trim, "-ar", String(rate), "-ac", "1", "-f", "s16le", "-"], { maxBuffer: 1 << 26 });
// Whisper hears every take not yet heard in one sitting: its model is half a gigabyte to load.
function listen() {
  const fresh = Object.keys(voices).flatMap((voice) => texts.map((text) => join(bank, voice, `${slug(text)}.mp3`))).filter((take) => !existsSync(take.replace(/mp3$/, "heard")));
  if (!fresh.length) return;
  const probes = fresh.map((take, i) => {
    const probe = join(bank, `hear-${i}.wav`);
    execFileSync("ffmpeg", ["-y", "-loglevel", "error", "-f", "s16le", "-ar", String(rate), "-ac", "1", "-i", "-", "-ar", "16000", probe], { input: cut(take) });
    return probe;
  });
  execFileSync("/opt/homebrew/bin/whisper-cli", ["-m", join(process.env.HOME, "Models/ggml-large-v3-turbo-q5_0.bin"), "-np", "-nt", "-otxt", ...probes], { stdio: "ignore", maxBuffer: 1 << 26 });
  fresh.forEach((take, i) => {
    writeFileSync(take.replace(/mp3$/, "heard"), readFileSync(`${probes[i]}.txt`, "utf8").trim());
    for (const file of [probes[i], `${probes[i]}.txt`]) rmSync(file, { force: true });
  });
}
function once(take, text) {
  const raw = cut(take), note = take.replace(/mp3$/, "heard");
  const heard = readFileSync(note, "utf8"), got = words(heard), want = words(text).length;
  if (got.length === want || (want === 1 && got.length < 2)) return { raw, heard };
  const twice = got.length === 2 * want && got.slice(0, want).join() === got.slice(want).join();
  const restart = got.length > want && got.slice(-want).join() === words(text).join(); // "Let go. Let go at the marks."
  if (!twice && !restart) return { raw, heard, odd: true };
  // The longest rest near the middle is between the two sayings; a false start is over by then too.
  const pcm = new Int16Array(raw.buffer, raw.byteOffset, raw.length >> 1), hop = rate / 100, frames = Math.floor(pcm.length / hop);
  const loud = Array.from({ length: frames }, (_, f) => Math.hypot(...pcm.subarray(f * hop, (f + 1) * hop)) / Math.sqrt(hop));
  const floor = Math.max(...loud) * 0.04; // About 28 dB under the take's peak.
  let best = null;
  for (let f = 0, from = -1; f <= frames; f++) {
    if (f < frames && loud[f] < floor) { if (from < 0) from = f; continue; }
    const mid = (from + f) / 2 / frames;
    if (from >= 0 && f - from >= 4 && mid > (restart ? 0.1 : 0.3) && mid < 0.7 && (!best || f - from > best[1] - best[0])) best = [from, f];
    from = -1;
  }
  if (!best) return { raw, heard, odd: true };
  return { raw: restart ? raw.subarray(Math.max(0, best[1] - 3) * hop * 2) : raw.subarray(0, (best[0] + 4) * hop * 2), heard };
}

// Every take, and again where one came out odd: twice more at the most.
await record();
listen();
const odd = () => Object.keys(voices).flatMap((voice) => texts.filter((text) => once(join(bank, voice, `${slug(text)}.mp3`), text).odd).map((text) => [voice, text]));
for (let round = 0; retake && round < 2; round++) {
  const again = odd();
  if (!again.length) break;
  for (const [voice, text] of again) for (const end of ["mp3", "heard"]) rmSync(join(bank, voice, `${slug(text)}.${end}`), { force: true });
  await record();
  listen();
}
if (billed) console.log(`${billed} characters billed`);
for (const [voice, text] of odd()) console.log(`✗ odd take: ${voice} "${text}", heard as: ${once(join(bank, voice, `${slug(text)}.mp3`), text).heard}`);

// 🎚️ An ad-lib sits back in the mix: the lows off, the consonants forward, pressed, with a short slap behind it.
const mix = "afade=t=in:d=0.01,areverse,afade=t=in:d=0.04,areverse," +
  "highpass=f=220,equalizer=f=3000:t=q:w=1.2:g=5,acompressor=threshold=-22dB:ratio=6:attack=3:release=80:makeup=7," +
  "aecho=0.9:0.5:95:0.22,loudnorm=I=-16:TP=-2:LRA=7,alimiter=limit=0.9:level=disabled";
mkdirSync(join(lib, "onebut"), { recursive: true });
const reels = {};
for (const voice of Object.keys(voices)) {
  reels[voice] = {};
  for (const [set, shown] of Object.entries(sets)) {
    const pcm = [Buffer.alloc(Math.round(gap * rate) * 2)], lines = {};
    let at = gap;
    for (const words of [...new Set(shown)]) {
      const take = join(bank, voice, `${slug(said(words))}.mp3`);
      const raw = execFileSync("ffmpeg", ["-loglevel", "error", "-f", "s16le", "-ar", String(rate), "-ac", "1", "-i", "-", "-af", mix, "-ar", String(rate), "-ac", "1", "-f", "s16le", "-"], { input: once(take, said(words)).raw, maxBuffer: 1 << 26 });
      const seconds = raw.length / 2 / rate;
      lines[words] = [+(at - lead).toFixed(3), +(at + seconds + tail).toFixed(3)];
      pcm.push(raw, Buffer.alloc(Math.round(gap * rate) * 2));
      at += seconds + gap;
    }
    const file = join(lib, "onebut", `adlibs-${voice}-${set}.mp3`);
    execFileSync("ffmpeg", ["-y", "-loglevel", "error", "-f", "s16le", "-ar", String(rate), "-ac", "1", "-i", "-", "-b:a", "96k", file], { input: Buffer.concat(pcm) });
    // Asked for by its own hash, as the calls are: a line's place is a share of the reel's length.
    const v = createHash("sha256").update(readFileSync(file)).digest("hex").slice(0, 12);
    reels[voice][set] = { file: `aesthetic.computer/lib/onebut/adlibs-${voice}-${set}.mp3?v=${v}`, length: +at.toFixed(3), lines };
    console.log(`${voice}/${set}: ${Object.keys(lines).length} ad-libs, ${at.toFixed(1)} s`);
  }
}

writeFileSync(join(lib, "onebut-adlibs.mjs"), `// onebut-adlibs, 26.12.28
// The ad-libs: what a one-button game tells the player to do, called out in
// the mix as the words come up (pop/bin/onebut-adlibs.mjs makes the takes and
// writes this file). There are two voices to hear against each other:
// \`jeffrey\` is @jeffrey's own, and \`prutti\` is Pruttivox, a synthetic voice
// of @prutti made with his consent. Each voice has one reel a set of games; a
// line is the words as the game shows them and its [start, end] in seconds.

export const adlibs = ${JSON.stringify(reels, (k, v) => (Array.isArray(v) ? JSON.stringify(v) : v), 2).replace(/"(\[[\d.,]*\])"/g, "$1")};
`);
