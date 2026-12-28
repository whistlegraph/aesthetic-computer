import { mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { voxWords } from "../../system/public/aesthetic.computer/lib/vox.mjs";
import { soundtrack, rate } from "../sound.mjs";
import { clamp, dialogue, fps, frames } from "./score.mjs";
import { effects } from "./effects.mjs";
import { glide, rms, speed } from "./voicing.mjs";

const out = new URL("../out/talk/", import.meta.url);
mkdirSync(out, { recursive: true });
const stamp = frame => new Date(Math.round(frame * 1000 / fps)).toISOString().slice(11, 23);
const lines = [];
const stride = rate / fps;
const cast = [new Float32Array(stride * frames), new Float32Array(stride * frames)];
const duck = new Float32Array(cast[0].length);
const foley = soundtrack(effects(), frames);

function voicePose(letter, amplitude) {
  if (amplitude < 0.026 || /[pbm]/.test(letter)) return "M";
  if (/[fvsztd]/.test(letter)) return "F";
  if (/[owu]/.test(letter)) return "O";
  if (/[iey]/.test(letter)) return "E";
  return amplitude > 0.29 ? "A" : "E";
}

for (const [name, start, pan] of dialogue) {
  const take = JSON.parse(readFileSync(new URL("../out/takes/" + name + ".json", import.meta.url)));
  const bytes = Buffer.from(take.pcm, "base64");
  const raw = Float32Array.from(new Int16Array(bytes.buffer, bytes.byteOffset, bytes.length / 2), v => v / 32768);
  const inSpace = name === "whoa";
  const pitch = take.role === "pip" ? 1.17 : 1;
  const clip = inSpace ? await glide(raw) : speed(raw, pitch);
  const al = take.alignment;
  const words = voxWords(al);
  const text = words.map(w => w.w).join(" ");
  const span = Math.round(clip.length * fps / take.rate);
  const levels = Array.from({ length: span }, (_, k) => {
    const center = Math.round((k + 0.7) * take.rate / fps);
    return rms(clip.subarray(Math.max(0, center - 690), center + 690));
  });
  const loud = Math.max(...levels);
  const poses = levels.map((v, k) => {
    const t = (k + 0.76) * pitch / fps;
    const j = al.character_end_times_seconds.findIndex(end => end > t);
    const c = al.characters[j]?.toLowerCase() || " ";
    const opening = clamp(Math.sqrt(v / loud) * 1.15);
    const shape = inSpace ? "O" : voicePose(c, v / loud);
    return shape + Math.round(opening * 9);
  }).join("");
  lines.push({ name, text, start, end: start + span, role: take.role, poses });
  console.log(String(start).padStart(3), String(start + span).padStart(3), text);
  const gain = (inSpace ? 0.195 : 0.255) / loud;
  const origin = start * stride;
  for (let i = 0; i < clip.length * 2; i++) {
    const t = i / rate;
    const p = inSpace ? Math.sin(t * 3 - 0.95) * 0.61 : pan;
    const a = Math.floor(i / 2);
    const y = i % 2 ? 0.5 * (clip[a] + (clip[a + 1] || 0)) : clip[a];
    const x = Math.tanh(y * gain * 1.25) * Math.min(1, i / 110, (clip.length * 2 - i) / 380);
    for (let c = 0; c < 2; c++) {
      const channel = cast[c];
      const at = origin + i;
      channel[at] += x * Math.sqrt(1 + (c ? p : -p));
      if (inSpace) {
        const delay = c ? 10811 : 15497;
        for (let d = 1; d <= 5; d++) channel[at + delay * d] += x * 0.38 ** d;
      } else {
        channel[at + (c ? 1065 : 743)] += x * 0.061;
        channel[at + (c ? 3675 : 2955)] += x * 0.028;
      }
    }
  }
  for (let i = -4500; i < clip.length * 2 + 7600; i++) {
    const w = clamp(Math.min(1 + i / 4500, 1 + (clip.length * 2 - i) / 7600));
    duck[origin + i] = Math.max(duck[origin + i], w * (inSpace ? 0.35 : 0.63));
  }
}

const master = new Float32Array(frames * stride * 2);
for (let i = 0; i < cast[0].length; i++) {
  for (let c = 0; c < 2; c++) {
    const sum = foley[c][i] * (1 - duck[i]) * 0.98 + cast[c][i];
    master[2 * i + c] = 0.88 * Math.tanh(sum * 1.51);
  }
}
writeFileSync(new URL("sound.f32", out), Buffer.from(master.buffer));
writeFileSync(new URL("lines.json", out), JSON.stringify(lines));
const captions = lines.map(({ text, start, end }) =>
  stamp(start) + " --> " + stamp(end) + "\n" + text).join("\n\n");
writeFileSync(new URL("Fetch.vtt", out), "WEBVTT\n\n" + captions + "\n");
console.log("stereo rms", rms(master).toFixed(4));
