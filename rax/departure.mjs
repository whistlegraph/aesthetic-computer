// The origin is the departing player's eye. The flare accelerates upward,
// leaving a spiral of cooling pixels and the name at the original altitude.
const hot = 0xfffceb, mint = 0x76fff0, gold = 0xffc85a, pink = 0xff67a9;
const lift = t => 6.8 * t * t;
export const DEPARTURE_MS = 2400;

export function departureLabel(label, age, still) {
  if (age >= DEPARTURE_MS) return '';
  if (still || age < 1820) return label;
  const fade = (age - 1820) / (DEPARTURE_MS - 1820);
  return [...label].map((c, i) => {
    const f = fade - .64 * ((i * .618) % 1);
    return f < 0 ? c : f < .16 ? '+' : f < .32 ? '.' : ' ';
  }).join('');
}

export function departureTrail(box, age, accent, still) {
  if (age < 0 || age >= DEPARTURE_MS) return;
  const t = age / 1000;
  const star = (x, y, z, w, ink) => {
    box(x, y, z, w * 5, w, w, ink);
    box(x, y, z, w, w * 7, w, ink);
    box(x, y, z, w, w, w * 5, ink);
  };
  if (still) return star(0, -.25, 0, .055, mint);
  const palette = [mint, accent, gold, pink, hot];
  if (t < 1.15) {
    const head = lift(t);
    // A stepped diamond makes the leading spark visible against the sky.
    box(0, head, 0, .31, .31, .31, mint);
    box(0, head, 0, .37, .16, .37, hot);
    box(0, head, 0, .2, .49, .2, hot);
    star(0, head, 0, .12, hot);
    // A split white core, then staggered bands of colour below the tip.
    for (let i = 0; i < 14; i++) {
      const a = i * 2.4, r = .045 + (i % 4) * .047;
      const length = (.5 + (i % 5) * .27) * (1 + t) * (1 - t / 1.15);
      const w = .046 + (i % 3) * .026;
      box(r * Math.cos(a), head - length / 2 - i * .023, r * Math.sin(a),
        w, length, w, i < 3 ? hot : palette[i % 5]);
    }
  }
  // Each ember starts in the wake, coasts outward and drops under gravity.
  for (let i = 0; i < 64; i++) {
    const birth = i / 72, dt = t - birth, life = .64 + (i % 7) * .14;
    if (dt < 0 || dt >= life) continue;
    const a = i * 2.4 + dt, r = .13 + dt * (.28 + (i % 5) * .14);
    const x = r * Math.cos(a), z = r * Math.sin(a);
    const y = lift(birth) - (i % 6) * .25 + dt * (.55 + birth) - .94 * dt * dt;
    if (y < -1.6) continue;
    const w = (.055 + (i % 3) * .019) * (1 - (dt / life) ** 2);
    if (i % 9 === 0) star(x, y, z, w * .55, hot);
    else box(x, y, z, w, w * (1 + 3 * (1 - dt / life)), w, palette[i % 5]);
  }
}
