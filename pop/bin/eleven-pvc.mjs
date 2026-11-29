#!/usr/bin/env node
// eleven-pvc.mjs — ElevenLabs Professional Voice Clone, step by step.
//
//   create  "Name" dir/       new PVC + upload every audio file in dir/ (30+ min wanted)
//   status  <voice_id>        samples, verification and training state
//   captcha <voice_id>        save the verification phrase image the speaker must read
//   verify  <voice_id> rec    upload the speaker's recording of that phrase
//   train   <voice_id>        start training (after verification)
//
// Account: ELEVENLABS_ACCOUNT=fuser|ac (see elevenlabs-key.mjs).
// The speaker has to verify their own voice; nobody can do that for them.

import { readFileSync, writeFileSync, readdirSync, existsSync } from "node:fs";
import { join, extname, basename } from "node:path";
import { elevenLabsKey, elevenLabsAccount } from "./elevenlabs-key.mjs";

const KEY = elevenLabsKey();
const API = "https://api.elevenlabs.io/v1";
const [cmd, a, b] = process.argv.slice(2);
console.log(`account: ${elevenLabsAccount()}`);

async function call(method, path, body, json = true) {
  const headers = { "xi-api-key": KEY };
  if (body && !(body instanceof FormData)) { headers["content-type"] = "application/json"; body = JSON.stringify(body); }
  const r = await fetch(`${API}${path}`, { method, headers, body });
  if (!r.ok) throw new Error(`${method} ${path} ${r.status}: ${(await r.text()).slice(0, 400)}`);
  return json ? r.json() : r;
}
const blob = (f) => new Blob([readFileSync(f)], { type: extname(f) === ".wav" ? "audio/wav" : "audio/mpeg" });

if (cmd === "create") {
  const { voice_id } = await call("POST", "/voices/pvc", { name: a, language: "en", description: "Professional voice clone, consented." });
  console.log(`✓ created ${a}: ${voice_id}`);
  for (const f of readdirSync(b).filter((f) => /\.(mp3|wav|m4a|flac)$/i.test(f)).sort()) {
    const form = new FormData();
    form.append("files", blob(join(b, f)), basename(f));
    await call("POST", `/voices/pvc/${voice_id}/samples`, form);
    console.log(`  ↑ ${f}`);
  }
  console.log(`next: the speaker verifies (captcha ${voice_id}), then train ${voice_id}`);
} else if (cmd === "status") {
  const v = await call("GET", `/voices/${a}`);
  console.log(JSON.stringify({ name: v.name, category: v.category, verification: v.voice_verification, fine_tuning: v.fine_tuning?.state, samples: v.samples?.length }, null, 2));
} else if (cmd === "captcha") {
  const r = await call("GET", `/voices/pvc/${a}/captcha`, null, false);
  const out = `captcha-${a}.${(r.headers.get("content-type") || "").includes("json") ? "json" : "png"}`;
  writeFileSync(out, Buffer.from(await r.arrayBuffer()));
  console.log(`✓ ${out} — the speaker reads this aloud and records it`);
} else if (cmd === "verify") {
  const form = new FormData();
  form.append("recording", blob(b), basename(b));
  console.log(await call("POST", `/voices/pvc/${a}/captcha`, form));
} else if (cmd === "live") {
  // The phrase expires within about a minute, so do it all at once:
  // fetch → show on screen → ping → record 8 s from the mic → upload.
  const { execFileSync } = await import("node:child_process");
  const mic = b || "2"; // avfoundation audio index; `ffmpeg -f avfoundation -list_devices true -i ""`
  const r = await call("GET", `/voices/pvc/${a}/captcha`, null, false);
  const png = `/tmp/pvc-captcha-${a}.png`, wav = `/tmp/pvc-verify-${a}.wav`;
  writeFileSync(png, Buffer.from(await r.arrayBuffer()));
  execFileSync("open", ["-a", "Preview", png]);
  console.log("read the phrase on screen aloud after the ping…");
  // the window is tight (a 13 s round trip was refused as "time limit exceeded"),
  // so no pause: ping, 7 s take, trim the silence, upload
  execFileSync("afplay", ["/System/Library/Sounds/Ping.aiff"]);
  // the real binary: the performance-guard ffmpeg shim runs at utility priority,
  // which drops live mic samples (an 8 s take came out 2 s long)
  const ffmpeg = existsSync("/opt/homebrew/bin/ffmpeg") ? "/opt/homebrew/bin/ffmpeg" : "ffmpeg";
  execFileSync(ffmpeg, ["-nostdin", "-loglevel", "error", "-y", "-f", "avfoundation", "-i", `:${mic}`, "-t", "7", "-ac", "1", "-ar", "44100",
    "-af", "silenceremove=start_periods=1:start_threshold=-45dB,areverse,silenceremove=start_periods=1:start_threshold=-45dB,areverse", wav]);
  execFileSync("afplay", ["/System/Library/Sounds/Pop.aiff"]);
  const form = new FormData();
  form.append("recording", blob(wav), basename(wav));
  console.log(await call("POST", `/voices/pvc/${a}/captcha`, form));
} else if (cmd === "train") {
  console.log(await call("POST", `/voices/pvc/${a}/train`, { model_id: "eleven_multilingual_v2" }));
} else {
  console.log("usage: eleven-pvc.mjs create|status|captcha|verify|train ...");
}
