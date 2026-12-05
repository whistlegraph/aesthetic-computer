// dynamics.mjs — velocity as a variable to compose with (@jeffrey 2026-12-04: "can we now
// consider velocity of percussion and piano as a variable for us to compose with and add
// drama with"). One score, in composed bars, read by the piano (where velocity also picks
// the upright's sample layer: harder is more hammer, not only louder) and by the drums.
//
//   HAIRPINS  [from, to, start, end]: a level that swells or falls across bars.
//             Unlisted bars sit at 1.
//   SUBITO    bars that drop or jump at once (a hush, a slam).
//   ACCENT    how each part leans inside a bar, by section: which beats are heavy.
//
// dyn(bar, beat, part) → a velocity multiplier (≈0.4–1.3).

export const HAIRPINS = [
  [100, 104, 0.85, 0.95],   // the waltz (its own shaping does the rest)
  [0, 8, 0.95, 1.1],        // the march leans harder and harder into the drop
  [8, 12, 1.2, 1.0],        // the drop lands at its heaviest and settles
  [12, 16, 0.92, 0.92],
  [16, 20, 0.62, 0.7],      // the call: the band hushes so two friends can talk
  [20, 24, 0.7, 1.15],      // the butters climb into chorus 1
  [24, 32, 1.08, 1.0],
  [72, 76, 0.85, 1.25],     // the break builds to everything (it was "so empty" from a whisper)
  [76, 80, 1.25, 1.1],      // the finale slams in
  [80, 84, 1.05, 1.2],      // and climbs again into the room
  [84, 92, 1.0, 1.05],      // the room choir: full hands under 128 voices
  [92, 98, 0.95, 0.8],      // the bedroom: it lets go (gently — the last chord still has to sound)
];

export const SUBITO = { 16: 0.5 };   // the first beat of these bars, at once

const ACCENT = {
  piano: { march: [1.12, 0.84, 1.0, 0.84, 1.06, 0.84, 1.0, 0.84], lilt: [1.06, 0.9, 0.95, 1.08, 0.9, 0.95, 1.06, 0.88] },
  drums: { pocket: [1.1, 0.82, 1.0, 0.82, 1.05, 0.82, 1.0, 0.9], drive: [1.15, 0.9, 1.08, 0.9, 1.15, 0.9, 1.08, 0.95] },
};

const level = (bar) => {
  for (const [a, z, v0, v1] of HAIRPINS) if (bar >= a && bar < z) return [a, z, v0, v1];
  return null;
};

export function dyn(bar, beat, part = "piano") {
  const b = Math.floor(bar), x = Math.max(0, Math.min(3.999, beat));
  const h = level(b);
  let v = 1;
  if (h) { const [a, z, v0, v1] = h; v = v0 + (v1 - v0) * ((b - a + x / 4) / (z - a)); }
  if (SUBITO[b] && x < 1) v *= SUBITO[b];
  const style = part === "drums" ? (b >= 72 && b < 92 ? "drive" : "pocket") : (b >= 16 && b < 24 ? "lilt" : "march");
  const acc = ACCENT[part === "drums" ? "drums" : "piano"][style][Math.floor(x * 2) % 8];
  return v * acc;
}
