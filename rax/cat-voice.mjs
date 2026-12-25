// 😼 Raxcat's voice (2026-12-24, @jeffrey: "cooler meows"). A call is one throat and one mouth: a buzz whose pitch
// bends, a rasp when she means it, and three resonances that move as the mouth opens and shuts, which is what makes
// "m-ee-ow" of it and not a beep. Samples in, no audio API: the page plays them (sfx.mjs cat), and a film can write them.
//
// Each shape is lines of [when 0…1, value]: `hz` the pitch, `mouth` where it is between the vowels below, `loud` and `rasp`.
const TAU = Math.PI * 2;
// (A small animal's: shorter than ours, so the resonances stand higher.)
const VOWELS = [[330, 1150, 2900], [560, 2950, 4100], [1280, 2250, 3900], [860, 1330, 3300], [400, 850, 2900]]; // m ee ah ow oo
const M = 0, EE = 1, AH = 2, OW = 3, OO = 4;
const CALLS = Object.freeze({
  meow: [
    { s: .82, hz: [[0, 400], [.22, 640], [.5, 690], [1, 330]], mouth: [[0, M], [.12, M], [.26, EE], [.5, AH], [.74, OW], [1, OO]], loud: [[0, 0], [.07, .4], [.3, .9], [.55, 1], [1, 0]], rasp: [[0, .1], [1, .25]] },
    // asked, not told: it goes up at the end
    { s: .62, hz: [[0, 430], [.35, 560], [.6, 610], [1, 980]], mouth: [[0, M], [.18, M], [.4, EE], [.75, AH], [1, EE]], loud: [[0, 0], [.1, .5], [.5, 1], [.85, .8], [1, 0]], rasp: [[0, 0], [1, .05]] },
    // the long complaint, with a turn in the middle
    { s: 1.25, hz: [[0, 360], [.15, 600], [.35, 520], [.52, 760], [.75, 560], [1, 270]], mouth: [[0, M], [.1, M], [.2, EE], [.38, OW], [.55, AH], [.8, OW], [1, OO]], loud: [[0, 0], [.06, .5], [.25, .9], [.38, .6], [.56, 1], [1, 0]], rasp: [[0, .15], [.5, .35], [1, .5]] },
  ],
  mew: [
    { s: .3, hz: [[0, 780], [.3, 1020], [1, 690]], mouth: [[0, M], [.2, EE], [.7, EE], [1, OO]], loud: [[0, 0], [.15, .8], [.4, 1], [1, 0]], rasp: [[0, 0], [1, 0]] },
    { s: .22, hz: [[0, 690], [1, 1080]], mouth: [[0, M], [.4, EE], [1, EE]], loud: [[0, 0], [.2, 1], [1, 0]], rasp: [[0, 0], [1, 0]] },
  ],
  // hit: knocked out of her
  mrow: [
    { s: .7, hz: [[0, 300], [.14, 380], [.3, 980], [.48, 860], [1, 300]], mouth: [[0, M], [.16, OO], [.3, AH], [.6, OW], [1, OO]], loud: [[0, 0], [.05, .7], [.3, 1], [.6, .8], [1, 0]], rasp: [[0, .9], [.2, .5], [1, .4]] },
    { s: .55, hz: [[0, 520], [.12, 1150], [.4, 900], [1, 380]], mouth: [[0, EE], [.2, AH], [.6, OW], [1, OO]], loud: [[0, 0], [.04, 1], [.5, .9], [1, 0]], rasp: [[0, .4], [1, .7]] },
  ],
  // hit again in the air: all the way up, round the bend and down
  wail: [
    { s: 1.5, hz: [[0, 420], [.12, 900], [.3, 1420], [.42, 1180], [.55, 1360], [.68, 980], [.8, 760], [1, 240]], mouth: [[0, M], [.08, EE], [.25, AH], [.42, EE], [.55, AH], [.75, OW], [1, OO]], loud: [[0, 0], [.05, .8], [.3, 1], [.7, .9], [1, 0]], rasp: [[0, .3], [.4, .2], [.7, .6], [1, .9]] },
  ],
  // enough
  yowl: [
    { s: .95, hz: [[0, 700], [.1, 1240], [.45, 1080], [.6, 1200], [1, 420]], mouth: [[0, EE], [.15, AH], [.5, AH], [.7, OW], [1, OW]], loud: [[0, 0], [.03, 1], [.6, 1], [1, 0]], rasp: [[0, 1], [.3, .7], [1, 1]] },
  ],
  trill: [
    { s: .42, hz: [[0, 480], [1, 820]], mouth: [[0, M], [.6, OO], [1, EE]], loud: [[0, 0], [.1, .8], [.8, 1], [1, 0]], rasp: [[0, 0], [1, 0]], roll: 27 },
  ],
});
export const CAT_CALLS = Object.freeze(Object.keys(CALLS));
function along(line, t) {
  let i = 1;
  while (i < line.length - 1 && t > line[i][0]) i++;
  const [a, x] = line[i - 1], [b, y] = line[i], k = Math.max(0, Math.min(1, (t - a) / (b - a)));
  return x + (y - x) * k * k * (3 - 2 * k);
}
// One call as samples, its loudest at 1. No two the same: each is a little off the last in pitch and in length.
export function catCall(say, rate = 44100, random = Math.random) {
  const kinds = CALLS[say];
  if (!kinds) return null;
  const c = kinds[Math.floor(random() * kinds.length) % kinds.length], up = .9 + .22 * random(), seconds = c.s * (.92 + .2 * random());
  const n = Math.round(seconds * rate), out = new Float32Array(n), low = [0, 0, 0], band = [0, 0, 0], g = [0, 0, 0], gain = [1, .62, .3];
  let phase = random(), rough = 0, dc = 0, peak = 1e-6;
  for (let i = 0; i < n; i++) {
    const t = i / n, s = i / rate, rasp = along(c.rasp, t);
    if (i % 32 === 0) {
      const at = along(c.mouth, t), v = Math.min(3, Math.floor(at)), k = at - v;
      for (let f = 0; f < 3; f++) g[f] = Math.tan(Math.PI * Math.min(.45, (VOWELS[v][f] + (VOWELS[v + 1][f] - VOWELS[v][f]) * k) * (.94 + .06 * up) / rate));
      rough = random() * 2 - 1;
    }
    const wave = 1 + .022 * Math.sin(TAU * 6.3 * s) * Math.min(1, 3 * t) + .05 * rasp * rough, step = along(c.hz, t) * up * wave / rate;
    phase += step;
    const p = phase % 1;
    // A sawtooth with its corner rounded off, so it does not whistle back down from the top of the band.
    let x = 2 * p - 1;
    if (p < step) { const q = p / step; x -= q + q - q * q - 1; } else if (p > 1 - step) { const q = (p - 1) / step; x -= q * q + q + q + 1; }
    // The rasp: every other beat of the throat is weaker.
    x *= 1 - .75 * rasp * (Math.floor(phase) % 2);
    let y = .1 * x;
    for (let f = 0; f < 3; f++) {
      const r = .11 + .05 * f, a = g[f], hp = (x - low[f] - (r + a) * band[f]) / (1 + a * (a + r)), b = band[f] + a * hp;
      band[f] = b + a * hp; const l = low[f] + a * b; low[f] = l + a * b;
      y += gain[f] * r * b * 2.2;
    }
    if (c.roll) y *= .35 + .65 * Math.max(0, Math.sin(TAU * c.roll * s));
    y = Math.tanh((1 + rasp) * y) * along(c.loud, t);
    dc += .002 * (y - dc); out[i] = y -= dc;
    peak = Math.max(peak, Math.abs(y));
  }
  for (let i = 0; i < n; i++) out[i] = out[i] / peak * Math.min(1, i / 90, (n - 1 - i) / 300);
  return out;
}
