// Dialogue only. Keep the original takes and their letter timings together.
// Run explicitly to commission missing lines. Packing and rendering stay offline.
import { mkdirSync, existsSync, readFileSync, writeFileSync } from "node:fs";
import { createHash } from "node:crypto";
import { elevenLabsKey } from "../pop/bin/elevenlabs-key.mjs";
import { voxWords } from "../system/public/aesthetic.computer/lib/vox.mjs";

// Two stock voices from AC's say.js. No impersonations or voice uploads.
const cast = { pencil: "Xb7hH8MSUJpSbSDYk0k2", pip: "bIHbv24MWmeRgasZH58o" };
const script = [
  ["universe", "pencil", "[playful] Pip! I drew you the best stick in the universe!"],
  ["fly", "pip", "[curious] Can it fly?"],
  ["fetch", "pencil", "[mischievously] Let's find out. [shouts] Fetch!"],
  ["whoa", "pip", "[excited] Whoaaaa!"],
  ["nose", "pencil", "[amused] It's right under your nose!"],
  ["found", "pip", "[triumphant] Found it!"],
  ["wait", "pencil", "[startled] Wait!"],
  ["pencil", "pencil", "[bewildered] Pip... I'm a pencil."],
  ["sticks", "pip", "[delighted] You're a stick that makes sticks!"],
  ["point", "pencil", "[surprised] Huh. [wryly] Good point."],
];
const dir = new URL("./out/takes/", import.meta.url);
mkdirSync(dir, { recursive: true });
const requested = process.argv.slice(2);
for (const [name, role, text] of script) {
  if (requested.length && !requested.includes(name)) continue;
  const body = JSON.stringify({
    text, model_id: "eleven_v4", voice_settings: { stability: 0.5, similarity_boost: 0.75 },
  });
  const key = createHash("sha256").update(cast[role] + body).digest("hex").slice(0, 12);
  const file = new URL(name + ".json", dir);
  let take = existsSync(file) && JSON.parse(readFileSync(file, "utf8"));
  if (take?.key !== key) {
    if (take) throw Error("Keep the previous take under a different name before recasting " + name);
    const url = "https://api.elevenlabs.io/v1/text-to-speech/" + cast[role] +
      "/with-timestamps?output_format=pcm_24000";
    const response = await fetch(url, {
      method: "POST", headers: { "xi-api-key": elevenLabsKey("ac"), "content-type": "application/json" },
      body, signal: AbortSignal.timeout(60000),
    });
    if (!response.ok) {
      const { detail } = await response.json().catch(() => ({}));
      throw Error(name + " · " + response.status + " · " + (detail?.status || "speech request failed"));
    }
    const { alignment, audio_base64 } = await response.json();
    const pcm = Buffer.from(audio_base64, "base64");
    if (!alignment?.characters?.length || pcm.length < 2400 || pcm.length % 2) {
      throw Error("Incomplete recording for " + name);
    }
    take = { key, role, text, rate: 24000, alignment, pcm: audio_base64 };
    writeFileSync(file, JSON.stringify(take), { flag: "wx" });
  }
  console.log(name, (Buffer.from(take.pcm, "base64").length / 48000).toFixed(2),
    voxWords(take.alignment).map(({ w, s, e }) => w + "[" + s + "–" + e + "]").join(" "));
}
