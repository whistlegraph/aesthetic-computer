// Extend the middle of Pip's "whoa" with AC's live WORLD engine. The
// original actor supplies the attack. The flight path supplies the pitch.
import { readFileSync } from "node:fs";
import { ease, mix } from "./score.mjs";

const rate = 24000;
export function sample(x, pos) {
  const at = Math.floor(pos);
  return mix(x[at] || 0, x[at + 1] || 0, pos - at);
}

export function speed(x, factor) {
  return Float32Array.from({ length: Math.round(x.length / factor) }, (_, i) => sample(x, i * factor));
}

export function rms(x) {
  return Math.sqrt(x.reduce((s, v) => s + v * v, 0) / x.length);
}

export async function glide(take) {
  const wasm = readFileSync(new URL("../../system/public/aesthetic.computer/lib/aesthetivox.wasm", import.meta.url));
  const wasi = {
    fd_close: () => 8, fd_seek: () => 8, fd_write: () => 8,
    random_get(offset, len) {
      crypto.getRandomValues(new Uint8Array(api.memory.buffer, offset, len));
      return 0;
    },
  };
  const { instance } = await WebAssembly.instantiate(wasm, { wasi_snapshot_preview1: wasi });
  const api = instance.exports;
  api._initialize();
  let a = 0, b = take.length;
  while (a < b && Math.abs(take[a]) < 0.012) a++;
  while (b > a && Math.abs(take[b - 1]) < 0.012) b--;
  const dry = take.slice(Math.max(0, a - 480), b + 960);
  const ptr = api.malloc(dry.length * 8);
  new Float64Array(api.memory.buffer, ptr, dry.length).set(dry);
  const job = api.singer_create(ptr, dry.length, rate);
  api.singer_analyze_chunk(job, 0, api.singer_total_frames(job));
  const n = api.malloc(4);
  const out = api.singer_render_glyph(job, 58, 3010, n);
  const count = new Int32Array(api.memory.buffer, n, 1)[0];
  if (!out || count <= 0) throw Error("AesthetiVox returned an empty take");
  const held = Float32Array.from(new Float64Array(api.memory.buffer, out, count));
  api.free(out);
  api.free(n);
  api.singer_destroy(job);
  api.free(ptr);
  const result = new Float32Array(3 * rate), level = Math.min(5, rms(dry) / rms(held));
  let pos = 0;
  const path = new Float32Array(result.length);
  for (let i = 0; i < result.length; i++) {
    const t = i / rate;
    pos += 1.16 + 0.23 * Math.sin(t * 3.9 - 1.1) - 0.53 * ease(t, 1.75, 2.92)
      + 0.045 * Math.sin(t * 28);
    path[i] = pos;
  }
  for (let i = 0; i < result.length; i++) {
    const t = i / rate;
    const wet = sample(held, path[i] * (held.length - 1) / pos) * level;
    const front = sample(dry, i * 1.16);
    result[i] = mix(front, wet, ease(t, 0.30, 0.62)) * (1 - ease(t, 2.82, 3));
  }
  return result;
}
