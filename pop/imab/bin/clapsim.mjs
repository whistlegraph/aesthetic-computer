// clapsim.mjs — hand claps out of rax's blast physics (@jeffrey 2026-12-04: "can we work on
// our clap more … a clap sim that plays off our explosive rax sim … really get dynamic
// claps out").
//
// A clap is a very small explosion: two palms slam the air out from between them, and the
// cupped hands ring for a few milliseconds as a little resonator. So each clapper here is
//
//   the shock    rax/smash-sfx.mjs `report`: a Friedlander pulse, its jet and the hollow of
//                the room it is in, for a charge of `grams` (a few hundredths of a gram of
//                TNT's worth — a hard clap is a bigger one) heard `metres` off;
//   the cup      that shock through a two-pole resonance at the hollow of the hands (700 Hz
//                for a cupped clap, 2.2 kHz for flat palms), dying in 6-14 ms;
//   the person   their own force, cup and distance, a few ms early or late.
//
// clap({ force, hands, seed }) → Float32Array (48 kHz mono, peak ≈ force): `force` 0…1.3
// is how hard (louder, and lower and longer in the jet, as a bigger charge is), `hands` is
// how many people clap — one is a single dry clap, 32 is a room.
import { report } from "../../../rax/smash-sfx.mjs";

const SR = 48000;
const rng = (seed) => () => { seed = (seed * 1103515245 + 12345) & 0x7fffffff; return seed / 0x7fffffff; };
const shocks = new Map();
const shock = (grams, metres) => {
  const key = `${grams.toFixed(3)}:${metres.toFixed(1)}`;
  if (!shocks.has(key)) shocks.set(key, report(grams, metres, SR).subarray(0, Math.round(0.35 * SR)));
  return shocks.get(key);
};
const cache = new Map();

export function clap({ force = 1, hands = 1, seed = 1 } = {}) {
  const key = `${force.toFixed(2)}:${hands}:${seed}`;
  if (cache.has(key)) return cache.get(key);
  const r = rng(seed * 7919 + hands * 31 + 1), n = Math.round(0.4 * SR), out = new Float32Array(n);
  for (let p = 0; p < hands; p++) {
    const f = Math.max(0.15, force * (0.75 + 0.5 * r()));
    // the first clapper is close; a crowd spreads back through the room
    const metres = p === 0 ? 1.2 : 1.5 + 10 * r() ** 1.5;
    const grams = 0.02 + 0.22 * f * f;
    const s = shock(Math.round(grams * 50) / 50, Math.round(metres));
    const cup = 700 + 1500 * r(), ring = 0.006 + 0.008 * r();
    const w = 2 * Math.PI * cup / SR, rad = Math.exp(-1 / (ring * SR)), a1 = 2 * rad * Math.cos(w), a2 = -rad * rad;
    const lag = Math.round((p === 0 ? 0 : (r() + r() + r() - 1.5) * 0.012 + 0.004) * SR);
    const level = f / Math.sqrt(hands) * (p === 0 ? 1.3 : 1) * (1.5 / (1 + metres * 0.25));
    let y1 = 0, y2 = 0;
    for (let i = 0; i < s.length && i + lag < n; i++) {
      const y = s[i] * (1 - rad) * 6 + a1 * y1 + a2 * y2;
      y2 = y1; y1 = y;
      const j = i + lag;
      if (j >= 0) out[j] += level * (0.55 * s[i] + 0.8 * y);
    }
  }
  let pk = 1e-9;
  for (const v of out) pk = Math.max(pk, Math.abs(v));
  const scaled = out.map((v) => (v / pk) * Math.min(1.3, force));
  cache.set(key, scaled);
  return scaled;
}

// how many people clap, by composed bar (the voice count climbs, and so do the hands)
export function handsAt(bar) {
  if (bar < 8) return 1;               // the march: one person, quietly
  if (bar < 16) return 2;              // the drop
  if (bar < 24) return 2;              // the call
  if (bar < 32) return 6;              // chorus 1
  if (bar < 76) return 4 + Math.max(0, bar - 72);   // the break gathers people
  if (bar < 84) return 12;             // the finale
  return 32;                           // the room
}
