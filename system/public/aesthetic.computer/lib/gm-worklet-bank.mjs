// Notepat owns sample lookup and decoding. Send a mono root to the speaker
// once, then notes reference it by key and keep the usual synth lifecycle.
import { loadPatch } from "./gm.mjs";

export function createGmWorkletBank(context, port) {
  const ready = new Map();
  const pending = new Map();
  const limit = 32;

  async function warm(program, note) {
    const patch = await loadPatch(program, context);
    if (!patch) return;
    const root = patch.notes.reduce((a, b) => Math.abs(b - note) < Math.abs(a - note) ? b : a);
    const key = program + "/" + root;
    if (ready.has(key) || pending.has(key) || pending.size >= limit) return;
    pending.set(key, true);
    try {
      const buffer = await patch.prefetch(root);
      if (!buffer) return;
      const samples = buffer.getChannelData(0).slice();
      // The baked mallets are much quieter than the other UI samples. Match
      // their strikes once per root, before the usual cue volume and limiter.
      let peak = 0;
      for (const sample of samples) peak = Math.max(peak, Math.abs(sample));
      const uiTrim = peak > 0 ? Math.min(6, 0.62 / peak) : 1;
      let evict;
      if (ready.size >= limit) {
        evict = ready.keys().next().value;
        ready.delete(evict);
      }
      port.postMessage({ type: "gm:buffer", key, evict, samples }, [samples.buffer]);
      ready.set(key, { key, root, program, uiTrim });
    } finally {
      pending.delete(key);
    }
  }

  function voice(program, tone) {
    const note = Math.max(0, Math.min(127, 69 + 12 * Math.log2(tone / 440)));
    void warm(program, note).catch(() => {});
    let closest;
    for (const sample of ready.values()) {
      if (sample.program === program && (!closest || Math.abs(sample.root - note) < Math.abs(closest.root - note))) closest = sample;
    }
    if (!closest) return null;
    ready.delete(closest.key);
    ready.set(closest.key, closest);
    return { key: closest.key, uiTrim: closest.uiTrim, rootHz: 440 * 2 ** ((closest.root - 69) / 12) };
  }
  return { warm, voice };
}
