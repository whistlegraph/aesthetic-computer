// Recorded voices for a toon: reading a take, placing it and mixing it in.
// Lines are recorded with toons/takes.mjs.
import { createHash } from "node:crypto";
import { existsSync, readFileSync } from "node:fs";

export const rate = 24000;
export const folder = code => new URL(`./out/takes/${code}/`, import.meta.url);
export const request = ({ text }) => JSON.stringify({ text, model_id: "eleven_v4", voice_settings: { stability: 0.5, similarity_boost: 0.75 } });
export const stamp = line => createHash("sha256").update(line.voice + request(line)).digest("hex").slice(0, 12);

function mouth(letter, level) {
  if (level < 0.03 || /[pbm]/.test(letter)) return "M";
  if (/[fvsztd]/.test(letter)) return "F";
  if (/[owu]/.test(letter)) return "O";
  if (/[iey]/.test(letter)) return "E";
  return level > 0.3 ? "A" : "E";
}

/**
 * A recorded line, ready to place: trimmed, played at `speed` (above 1 is
 * faster and higher), levelled, with a mouth pose for every frame.
 * Returns null when the line has not been recorded.
 */
export function clip(code, { name, from, speed = 1, words, max }, fps = 24) {
  const file = new URL((from || name) + ".json", folder(code));
  if (!existsSync(file)) return null;
  const take = JSON.parse(readFileSync(file, "utf8"));
  const bytes = Buffer.from(take.pcm, "base64");
  const raw = Float32Array.from(new Int16Array(bytes.buffer, bytes.byteOffset, bytes.length / 2), v => v / 32768);
  let a = 0, b = raw.length;
  while (a < b && Math.abs(raw[a]) < 0.012) a++;
  while (b > a && Math.abs(raw[b - 1]) < 0.012) b--;
  a = Math.max(0, a - 360);
  b = Math.min(raw.length, b + 1800);
  // `words` stops the line after that many words; `max` after that many seconds.
  if (words) {
    let depth = 0, count = 0, inside = false, end = null;
    take.alignment.characters.forEach((c, i) => {
      if (c === "[") depth++;
      const letter = depth === 0 && /[A-Za-z0-9']/.test(c);
      if (letter && !inside) count++;
      if (letter && count === words) end = take.alignment.character_end_times_seconds[i];
      inside = letter || (inside && depth === 0 && !/\s/.test(c));
      if (c === "]") depth--;
    });
    if (end != null) b = Math.min(b, Math.round(end * rate) + 240);
  }
  if (max) b = Math.min(b, a + Math.round(max * speed * rate));
  const pcm = Float32Array.from({ length: Math.round((b - a) / speed) }, (_, i) => {
    const at = a + i * speed, k = Math.floor(at);
    return raw[k] + ((raw[k + 1] ?? raw[k]) - raw[k]) * (at - k);
  });
  const sorted = Float32Array.from(pcm, Math.abs).sort(), loud = sorted[Math.floor(sorted.length * 0.995)] || 1;
  for (let i = 0; i < pcm.length; i++) pcm[i] = Math.tanh(pcm[i] * 0.62 / loud * 1.2) * Math.min(1, i / 96, (pcm.length - i) / 600);
  const len = Math.ceil(pcm.length * fps / rate), al = take.alignment, levels = [];
  for (let k = 0; k < len; k++) {
    const centre = Math.round((k + 0.6) * rate / fps), from = Math.max(0, centre - 600), to = Math.min(pcm.length, centre + 600);
    let sum = 0;
    for (let i = from; i < to; i++) sum += pcm[i] * pcm[i];
    levels.push(Math.sqrt(sum / Math.max(1, to - from)));
  }
  const top = Math.max(...levels, 1e-6);
  let depth = 0;
  const said = al.characters.map(c => { if (c === "[") depth++; const out = depth === 0; if (c === "]") depth--; return out; });
  const poses = levels.map((v, k) => {
    const t = a / rate + (k + 0.6) / fps * speed;
    const j = al.character_end_times_seconds.findIndex((end, i) => said[i] && end > t);
    const shape = mouth(al.characters[j]?.toLowerCase() || " ", v / top);
    return shape + Math.round(Math.min(1, Math.sqrt(v / top) * 1.15) * 9);
  }).join("");
  return { name, pcm, len, poses };
}

/** 16-bit mono as base64: how a take travels inside a toon file. */
export const pack = pcm => Buffer.from(Int16Array.from(pcm, v => Math.round(Math.max(-1, Math.min(1, v)) * 32767)).buffer).toString("base64");
export function unpack(text) {
  const bytes = Buffer.from(text, "base64");
  return Float32Array.from(new Int16Array(bytes.buffer, bytes.byteOffset, bytes.length / 2), v => v / 32768);
}

/**
 * Lay a toon's recorded lines over its sound effects. `channels` is the
 * stereo effects track at `out` Hz; the effects dip while somebody speaks.
 */
export function dub(channels, toon, out = 48000) {
  const fps = toon.stage?.fps || 24, step = out / rate, duck = new Float32Array(channels[0].length).fill(1);
  const voice = [new Float32Array(channels[0].length), new Float32Array(channels[0].length)];
  for (const line of toon.lines || []) {
    const take = line.take && toon.takes?.[line.take];
    if (!take) continue;
    const pcm = unpack(take.pcm), origin = Math.round(line.f * out / fps), pan = line.pan || 0, gain = line.gain ?? 1;
    for (let i = 0; i < pcm.length * step; i++) {
      const at = i / step, k = Math.floor(at), x = (pcm[k] + ((pcm[k + 1] ?? 0) - pcm[k]) * (at - k)) * gain;
      for (let c = 0; c < 2; c++) {
        const side = Math.sqrt(1 + (c ? pan : -pan)), to = origin + i;
        if (to < voice[c].length) voice[c][to] += x * side;
        // Two short reflections put the voice in the same room as the effects.
        if (to + (c ? 1065 : 743) < voice[c].length) voice[c][to + (c ? 1065 : 743)] += x * 0.06;
        if (to + (c ? 3675 : 2955) < voice[c].length) voice[c][to + (c ? 3675 : 2955)] += x * 0.028;
      }
    }
    const from = origin - out * 0.08, to = origin + pcm.length * step + out * 0.12, ramp = out * 0.08;
    for (let i = Math.max(0, Math.floor(from)); i < Math.min(duck.length, to); i++) {
      duck[i] = Math.min(duck[i], 1 - (line.duck ?? 0.5) * Math.min(1, (i - from) / ramp, (to - i) / ramp));
    }
  }
  for (let c = 0; c < 2; c++) for (let i = 0; i < channels[c].length; i++) {
    channels[c][i] = Math.tanh((channels[c][i] * duck[i] * 0.8 + voice[c][i] * 0.95) * 1.1) / 1.1;
  }
  return channels;
}
