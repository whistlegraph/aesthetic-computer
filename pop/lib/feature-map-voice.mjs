// Run only inside the map builder's private Node worker. Give the browser
// singer its local WebAssembly binary, without loading media from the studio.
import { parentPort } from "node:worker_threads";
import { readFileSync } from "node:fs";
import { SONGS, renderPhones, joinSung } from "../../rax/drone-sfx.mjs";

if (!parentPort) throw Error("Run node pop/bin/feature-map.mjs");
const lib = new URL("../../system/public/aesthetic.computer/lib/", import.meta.url);
const wasm = new URL("aesthetivox.wasm", lib);
globalThis.fetch = async url => {
  if (String(url) !== wasm.href) throw Error("Expected the local singing engine");
  return new Response(readFileSync(wasm));
};
let reply;
globalThis.self = { postMessage: data => { reply = data; } };
await import(new URL("aesthetivox-worker.mjs", lib));

// The same 24 → 48 kHz linear conversion and peak as the studio WAV writer.
function encode(words) {
  const mono = joinSung(words, 24000);
  const up = Float32Array.from({ length: 2 * (mono.length - 1) }, (_, i) => {
    const a = mono[i >> 1];
    return i % 2 ? (a + mono[(i >> 1) + 1]) / 2 : a;
  });
  const gain = .89 / up.reduce((p, v) => Math.max(p, Math.abs(v)), 0);
  return Int16Array.from(up, v => Math.round(v * gain * 32767));
}

const lines = {};
let id = 0;
for (const [name, score] of Object.entries(SONGS)) {
  const words = [];
  for (const [phones, midi, milliseconds] of score) {
    const pcm = renderPhones(phones, 24000, { chirp: 0 });
    await self.onmessage({ data: { id: ++id, key: name + ":" + phones, pcm, midi, milliseconds } });
    if (reply?.id !== id || reply.error) throw Error(reply?.error || "Missing sung syllable");
    words.push(reply.samples);
  }
  lines[name] = encode(words);
  if (name === "hello") [lines.hel, lines.lo] = words.map(word => encode([word]));
}
parentPort.postMessage(lines);
