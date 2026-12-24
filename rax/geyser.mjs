// ⛲ Water blown up round the holiday mast every half minute, that is snow by
// the time it comes down (2026-12-24, @jeffrey: "what if we blasted water up
// from the center of bowl every 30 seconds and it become snow that fell down
// too … then snow could aggregate in the bowl over time"). All of it is read
// off the clock, so every page has the same blast and the same depth of snow,
// whoever has just come in, and nothing goes over the wire.
const TURN = Math.PI * 2, G = 9.8;
const hash = n => { const s = Math.sin(n * 12.9898 + 4.137) * 43758.5453; return s - Math.floor(s); };
const smooth = t => { t = Math.max(0, Math.min(1, t)); return t * t * (3 - 2 * t); };
const wrap = (n, span) => n - span * Math.floor(n / span);

// `every`: seconds from blast to blast. `blow`: how long one lasts. The snow
// gathers for `build` seconds and settles again in the rest of `round`, to
// `deep` metres more than there was and back.
export const GEYSER = Object.freeze({ every: 30, blow: 2.6, round: 1800, build: 1500, deep: .22 });
export const blastAt = utc => ({ n: Math.floor(utc / GEYSER.every), t: wrap(utc, GEYSER.every) });
export function gathered(utc) {
  const c = wrap(utc, GEYSER.round), { every, build, round, deep } = GEYSER;
  if (c >= build) return deep * (1 - smooth((c - build) / (round - build)));
  return deep * (Math.floor(c / every) + smooth((c % every - 4) / 9)) / (build / every);
}
// Grain `i` of blast `n`, `t` seconds in: water going up, snow coming down. Null before it leaves and once it has landed.
export function grainAt(n, i, count, t, floor) {
  const seed = i * 1.37 + n * 7.1, a = t - i / count * GEYSER.blow;
  if (a < 0) return null;
  const v = 13 + 5 * hash(seed) ** 2, top = v / G, way = hash(seed + .3) * TURN, up = Math.min(a, top), after = a - up;
  const reach = 10.5 * Math.sqrt(hash(seed + .6)), r = .3 + (.5 + 2.1 * hash(seed + .8) ** 1.5) * (up / top) ** 1.3 + (reach - 1) * (1 - Math.exp(-.42 * after)) * Math.min(1, after);
  const sink = 1.5 + 1.2 * hash(seed + .9), sway = .22 * Math.min(1, after) * Math.sin(after * 1.7 + seed);
  const x = Math.sin(way) * r + sway, z = Math.cos(way) * r + sway * .7;
  const y = .25 + v * up - G * up * up / 2 - sink * (after - (1 - Math.exp(-2 * after)) / 2);
  if (after && y < floor(x, z)) return null;
  return { x, y, z, vy: v - G * up, snow: smooth((a - top + .35) / .6), size: hash(seed + .5) };
}

// Its picture: `streak(p, vy, size, ink, k)`, `flake(x, y, z, size, ink, k)`, `strip(y0, y1, w0, w1, ink, k)`, `puff(x, y, z, size, much, own)`.
export function drawGeyser({ utc, count, floor, still, streak, flake, strip, puff }) {
  const { n, t } = blastAt(utc);
  if (t > 16) return;
  const force = smooth(t / .18) * (1 - smooth((t - GEYSER.blow + .5) / .9));
  if (force > 0 && !still) {
    // The jet itself, in pieces that shake; it comes up fast and falls away at the end.
    const tall = Math.min(11.5, 16 * t) * (.35 + .65 * force);
    for (let k = 0; k < 18; k++) {
      const shape = q => (.42 + 1.05 * (q / 18) ** 1.5) * (.72 + .5 * hash(q * 3.1 + Math.floor(utc * 24) * 1.7)) * (q === 18 ? .2 : 1);
      strip(tall * k / 18, tall * (k + 1) / 18, shape(k), shape(k + 1), 0x78c3f2, 4);
      strip(tall * k / 18, tall * (k + 1) / 18, shape(k) * .45, shape(k + 1) * .45, 0xeaf8ff, 5);
    }
  }
  for (let i = 0; i < count; i++) {
    const g = grainAt(n, i, count, t, floor);
    if (!g) continue;
    if (g.snow < .5) { if (!still) streak(g, g.vy, .035 + .07 * g.size, g.size > .5 ? 0x6fc0f2 : 0xd6f0ff, 7); }
    else flake(g.x, g.y, g.z, .035 + .045 * g.size, 0xf2f7ff, 7);
  }
  if (still) return;
  // Spray round its foot, and a cloud at the top where it freezes.
  for (let k = 0; k < 14; k++) { // (and spray torn off the jet as it goes up)
    const a = t - k * .17, y = 1.5 + 8.5 * hash(k * 2.3 + n), w = hash(k * 1.3 + n) * TURN;
    if (a > .2 && a < 1.5 && force > .1) puff(Math.sin(w) * (.4 + .06 * y + .6 * a), y - .4 * a, Math.cos(w) * (.4 + .06 * y + .6 * a), .5 + .7 * a, .7 * (1 - a / 1.5), k + 40);
  }
  for (let k = 0; k < 9; k++) {
    const a = t - k * .3, w = hash(k + n) * TURN;
    if (a > 0 && a < 1.7) puff(Math.sin(w) * (.4 + 1.5 * a), .35 + .5 * a, Math.cos(w) * (.4 + 1.5 * a), .3 + .6 * a, .8 * (1 - a / 1.7), k);
  }
  for (let k = 0; k < 16; k++) {
    const a = t - 1.1 - k * .16, w = hash(k * 1.9 + n) * TURN, r = .5 + 2.6 * hash(k + .4) * (1 - Math.exp(-.8 * Math.max(0, a)));
    if (a > 0 && a < 5) puff(Math.sin(w) * r, 9.5 + 4.5 * hash(k + .7) - .55 * a, Math.cos(w) * r, .6 + .45 * a, .75 * smooth(a / .4) * (1 - a / 5), k + 20);
  }
}
