// The same wrist voice for a baked line and a word in a score.
import { readFileSync } from "node:fs";
import { webcrypto } from "node:crypto";
import { renderPhones } from "../../rax/drone-sfx.mjs";

export const SPOKEN = 24000;
let vox;
async function singer() {
  if (vox) return vox;
  let instance;
  const wasi = { fd_close: () => 8, fd_seek: () => 8, fd_write: () => 8, random_get(offset, length) { webcrypto.getRandomValues(new Uint8Array(instance.exports.memory.buffer, offset, length)); return 0; } };
  ({ instance } = await WebAssembly.instantiate(readFileSync(new URL("../../system/public/aesthetic.computer/lib/aesthetivox.wasm", import.meta.url)), { wasi_snapshot_preview1: wasi }));
  instance.exports._initialize();
  return (vox = instance.exports);
}
// one word, sung: the worker's render (aesthetivox-worker.mjs), room tone trimmed, at its note for `ms`
export async function sing(phones, midi, ms) {
  const api = await singer(), pcm = renderPhones(phones, SPOKEN, { chirp: 0 });
  let peak = 0; for (const v of pcm) peak = Math.max(peak, Math.abs(v));
  const th = Math.max(.001, peak * .012); let a = 0, b = pcm.length;
  while (a < b && Math.abs(pcm[a]) < th) a++; while (b > a && Math.abs(pcm[b - 1]) < th) b--;
  const region = pcm.subarray(Math.max(0, a - 240), b + 480), input = api.malloc(region.length * 8);
  new Float64Array(api.memory.buffer, input, region.length).set(region);
  const s = api.singer_create(input, region.length, SPOKEN); api.singer_analyze_chunk(s, 0, api.singer_total_frames(s));
  const len = api.malloc(4), out = api.singer_render_glyph(s, midi, ms, len), count = new Int32Array(api.memory.buffer, len, 1)[0];
  const y = Float32Array.from(new Float64Array(api.memory.buffer, out, count));
  api.free(out); api.free(len); api.singer_destroy(s); api.free(input);
  return y;
}
