// 🎹 The walkway piano's sound: General MIDI samples, AC's own, as Notepat
// plays them. Each stone sounds from its own place. A note is held for as
// long as a foot is on its stone, and one nobody lets go is let go after
// HOLD_MS. Before a voice's samples arrive its notes are a plain tone.
import { createGmBridge } from './ac/lib/notepat-gm-bridge.mjs';
import { setGMAssetBase } from './ac/lib/gm.mjs';

const HOLD_MS = 7000, RELEASE = 0.3;
export function createWalkwayPiano(sfx) {
  setGMAssetBase('https://assets.aesthetic.computer/gm');
  const feet = new Map(), timers = new Map();
  let outputs = new Map(), outputsOf = null, stone = null, serial = 0, program = 0, played = false;
  // One output a stone, made when the stone is first played.
  function destination(ctx) {
    if (outputsOf !== ctx) { outputsOf = ctx; outputs = new Map(); }
    if (!outputs.has(stone.place)) outputs.set(stone.place, sfx.sampleOutput(stone.at));
    return outputs.get(stone.place);
  }
  const gm = createGmBridge({ context: () => sfx.audio, destination });
  function off(id) {
    const n = feet.get(id);
    if (n === undefined) return;
    feet.delete(id);
    clearTimeout(timers.get(n));
    timers.delete(n);
    gm.stop(n, RELEASE);
  }
  return {
    // The room's voice: a General MIDI program, 0 to 127. Its samples are fetched once the piano has been played here.
    voice(next) {
      if (next === program) return;
      program = next;
      if (played) void gm.program(program);
    },
    // `id` is whose foot, `key` the stone's key (0 is A0), `strength` 0 to 1.
    on(id, at, key, strength, place = key) {
      if (!sfx.ready || !(strength > 0)) return;
      off(id);
      const n = ++serial;
      feet.set(id, n);
      stone = { at, place };
      played = true;
      void gm.note({ id: n, program, note: key + 21, velocity: Math.round(60 + 60 * Math.min(1, strength)) });
      timers.set(n, setTimeout(() => { if (feet.get(id) === n) off(id); }, HOLD_MS));
    },
    off,
  };
}
