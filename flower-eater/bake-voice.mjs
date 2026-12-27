// Optional. The game and packer use the included 28 second reel.
// Recut it only after editing the timing table or re-rendering pop/flwe.
import { readFileSync, readdirSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { spawnSync } from "node:child_process";
import {
  cuts,
  gap,
  lead,
  missMs,
  reelMs,
} from "../system/public/aesthetic.computer/lib/flower-eater/voice.mjs";

const vox = new URL("../pop/flwe/vox/", import.meta.url);
const out = new URL(
  "../system/public/aesthetic.computer/lib/flower-eater/radio.mp3",
  import.meta.url,
);
const names = readdirSync(vox);
const rate = 48; // samples per millisecond
const mix = new Float32Array(reelMs * rate);
let pos = 0,
  seed = 29;
const air = () => (seed = (Math.imul(seed, 1664525) + 1013904223) | 0) / 2147483648;
for (const [take, start, end] of cuts) {
  const file = names.find(
    (n) => n.startsWith(String(take).padStart(2, "0") + "-") && n.endsWith(".wav"),
  );
  if (!file) throw Error("Missing local flwe vocal " + take);
  const wav = readFileSync(new URL(file, vox));
  if (
    wav.toString("ascii", 36, 40) !== "data" ||
    wav.readUInt32LE(24) !== 48000 ||
    wav.readUInt16LE(20) !== 1 ||
    wav.readUInt16LE(22) !== 1 ||
    wav.readUInt16LE(34) !== 16 ||
    wav.length < 44 + end * rate * 2
  )
    throw Error("Expected 48 kHz mono 16-bit PCM from aesthetivox: " + file);
  const samples = (end - start) * rate;
  let peak = 1;
  const get = (i) => wav.readInt16LE(44 + 2 * (start * rate + i));
  for (let i = 0; i < samples; i++) peak = Math.max(peak, Math.abs(get(i)));
  pos += lead * rate;
  for (let i = 0; i < samples; i++) {
    const t = i / rate;
    const fade = Math.min(1, t / 6, (samples - i) / rate / 39);
    // Two little papery snaps under the attack.
    const crunch = 0.16 * air() * (Math.exp(-t / 8) + 0.7 * Math.exp(-Math.abs(t - 33) / 5));
    mix[pos++] = fade * ((0.84 * get(i)) / peak + crunch);
  }
  pos += (gap - lead) * rate;
}
// Closing on air. A falling pop with a little breath, no voice.
let phase = 0;
for (let i = 0; i < missMs * rate; i++) {
  const t = Math.max(0, i / rate - lead);
  phase += (Math.PI * 2 * (67 + 256 * Math.exp(-t / 34))) / 48000;
  mix[pos++] = Math.min(1, t / 4) * Math.exp(-t / 40) * (0.58 * Math.sin(phase) + air() * 0.12);
}
if (pos !== mix.length || reelMs > 29800) throw Error("Invalid reel length");
const pcm = Buffer.alloc(mix.length * 2);
mix.forEach((v, i) => pcm.writeInt16LE(Math.round(v * 32767), i * 2));
const encoded = spawnSync(
  "lame",
  [
    "--silent",
    "--noreplaygain",
    "-r",
    "-s",
    "48",
    "--bitwidth",
    "16",
    "--signed",
    "--little-endian",
    "-m",
    "m",
    "-b",
    "56",
    "--resample",
    "24",
    "-",
    fileURLToPath(out),
  ],
  { input: pcm },
);
if (encoded.status !== 0) throw encoded.error ?? Error(encoded.stderr.toString());
const mp3 = readFileSync(out);
if (mp3.toString("base64").length > 300000) throw Error("Reel exceeds the .oskie sample limit");
console.log(cuts.length + " bites and one miss, " + reelMs + " ms, " + mp3.length + " bytes");
