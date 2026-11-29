#!/usr/bin/env node
// fuser-carol.mjs — FuserCarol, a composite choir test for the Fuser voices.
// Each voice says its own name in turn, then everyone shouts "FUSER!" at once.
// One carol per inflection, so the voices can be compared side by side and
// each voice's best defaults found and written back to the vault.
//
//   node pop/bin/fuser-carol.mjs                        # every inflection below
//   node pop/bin/fuser-carol.mjs excited whispers       # just these
//   node pop/bin/fuser-carol.mjs --defaults             # each voice's own tuned defaults
//
// Voices and defaults: vault fuser/elevenlabs-voices.json (always the Fuser key).
// Renders are cached by text+settings, so re-runs only pay for new takes.
// Output: ~/Desktop/fuser-voices/carol/fusercarol-<inflection>.mp3

import { readFileSync, writeFileSync, existsSync, mkdirSync } from "node:fs";
import { createHash } from "node:crypto";
import { execFileSync } from "node:child_process";
import { homedir } from "node:os";
import { join, resolve, dirname } from "node:path";
import { fileURLToPath } from "node:url";
import { elevenLabsKey } from "./elevenlabs-key.mjs";

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const VAULT = process.env.AC_VAULT || join(ROOT, "aesthetic-computer-vault");
const BOOK = JSON.parse(readFileSync(join(VAULT, "fuser/elevenlabs-voices.json"), "utf8"));
const KEY = elevenLabsKey("fuser");
const OUT = join(homedir(), "Desktop/fuser-voices/carol"), CACHE = join(OUT, "cache");
mkdirSync(CACHE, { recursive: true });

const INFLECTIONS = ["excited", "proud", "playful", "whispers", "sings"];
const args = process.argv.slice(2);
const USE_DEFAULTS = args.includes("--defaults");
const runs = USE_DEFAULTS ? ["defaults"] : (args.filter((a) => !a.startsWith("--")).length ? args.filter((a) => !a.startsWith("--")) : INFLECTIONS);

const first = (name) => name.split(" ")[0];

async function say(voice, text) {
  const d = voice.defaults || {};
  const body = {
    text, model_id: d.model_id || "eleven_v3",
    voice_settings: { stability: d.stability ?? 0.5, similarity_boost: d.similarity_boost ?? 0.8, style: d.style ?? 0, speed: d.speed ?? 1 },
  };
  const file = join(CACHE, createHash("sha1").update(voice.voice_id + JSON.stringify(body)).digest("hex").slice(0, 12) + ".mp3");
  if (existsSync(file)) return file;
  const r = await fetch(`https://api.elevenlabs.io/v1/text-to-speech/${voice.voice_id}?output_format=mp3_44100_128`, {
    method: "POST", headers: { "xi-api-key": KEY, "content-type": "application/json" }, body: JSON.stringify(body),
  });
  if (!r.ok) throw new Error(`${voice.name}: ${r.status} ${(await r.text()).slice(0, 200)}`);
  writeFileSync(file, Buffer.from(await r.arrayBuffer()));
  return file;
}

// trim leading/trailing silence so names land tight and the shouts line up
const TRIM = "silenceremove=start_periods=1:start_threshold=-45dB,areverse,silenceremove=start_periods=1:start_threshold=-45dB,areverse";

for (const run of runs) {
  const names = [], shouts = [];
  for (const id of BOOK.carol_order) {
    const v = BOOK.voices[id];
    const tag = run === "defaults" ? v.defaults?.inflection : run;
    const pre = tag ? `[${tag}] ` : "";
    names.push(await say(v, `${pre}${first(v.name)}!`));
    shouts.push(await say(v, `[shouting] FUSER!`));
  }
  const inputs = [...names, ...shouts].flatMap((f) => ["-i", f]);
  const n = names.length;
  const parts = names.map((_, i) => `[${i}:a]${TRIM},aresample=44100,apad=pad_dur=0.25[n${i}]`).join(";");
  const sh = shouts.map((_, i) => `[${n + i}:a]${TRIM},aresample=44100[s${i}]`).join(";");
  const graph = `${parts};${sh};` +
    `${shouts.map((_, i) => `[s${i}]`).join("")}amix=inputs=${n}:normalize=0,volume=0.6,apad=pad_dur=0.6[all];` +
    `${names.map((_, i) => `[n${i}]`).join("")}[all]concat=n=${n + 1}:v=0:a=1,loudnorm=I=-16:TP=-1.5[o]`;
  const out = join(OUT, `fusercarol-${run}.mp3`);
  execFileSync("ffmpeg", ["-loglevel", "error", "-y", ...inputs, "-filter_complex", graph, "-map", "[o]", "-b:a", "192k", out]);
  console.log(`✓ ${run} → ${out}`);
}
