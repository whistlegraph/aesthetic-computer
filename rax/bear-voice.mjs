// 🐻 Raxbear's voice. A call is one throat and one mouth: a buzz whose pitch bends, a rasp when she means it, and three
// resonances that move as the mouth opens and shuts. (It was Raxcat's, 2026-12-24, @jeffrey: "cooler meows"; the calls keep
// the names the room sends, and each is what a grizzly makes of it: a moan, a huff, a bark, a bawl, a roar and a chuffing.)
// Samples in, no audio API: the page plays them (sfx.mjs cat), and a film can write them.
//
// Each shape is lines of [when 0…1, value]: `hz` the pitch, `mouth` where it is between the vowels below, `loud` and `rasp`.
const TAU = Math.PI * 2;
// (A big animal's: a throat twice as long as ours, so the resonances stand low.)
const VOWELS = [[190, 640, 1650], [300, 1500, 2300], [620, 1100, 2100], [450, 760, 1900], [240, 520, 1700]]; // m ee ah ow oo
const M = 0, EE = 1, AH = 2, OW = 3, OO = 4;
const CALLS = Object.freeze({
  // meow: a moan, to whoever she sits by
  meow: [
    { s: 1.1, hz: [[0, 96], [.25, 132], [.6, 124], [1, 78]], mouth: [[0, M], [.15, OO], [.4, AH], [.75, OW], [1, OO]], loud: [[0, 0], [.1, .5], [.4, 1], [.7, .8], [1, 0]], rasp: [[0, .3], [1, .55]] },
    { s: .8, hz: [[0, 110], [.5, 150], [1, 118]], mouth: [[0, M], [.3, OW], [.7, AH], [1, OO]], loud: [[0, 0], [.15, .7], [.5, 1], [1, 0]], rasp: [[0, .2], [1, .4]] },
    // the long complaint, with a turn in the middle
    { s: 1.7, hz: [[0, 88], [.2, 128], [.4, 104], [.6, 146], [1, 70]], mouth: [[0, M], [.12, OO], [.3, OW], [.55, AH], [.8, OW], [1, OO]], loud: [[0, 0], [.08, .5], [.3, .9], [.42, .6], [.6, 1], [1, 0]], rasp: [[0, .35], [.5, .5], [1, .8]] },
  ],
  // mew: a huff, blown out
  mew: [
    { s: .28, hz: [[0, 150], [.3, 124], [1, 84]], mouth: [[0, OO], [.3, OW], [1, OO]], loud: [[0, 0], [.08, 1], [.4, .7], [1, 0]], rasp: [[0, .9], [1, 1]] },
    { s: .2, hz: [[0, 132], [1, 92]], mouth: [[0, OW], [1, OO]], loud: [[0, 0], [.1, 1], [1, 0]], rasp: [[0, 1], [1, 1]] },
  ],
  // mrow: hit, and it is knocked out of her as a bark
  mrow: [
    { s: .6, hz: [[0, 150], [.15, 250], [.4, 205], [1, 100]], mouth: [[0, OO], [.15, AH], [.6, OW], [1, OO]], loud: [[0, 0], [.04, 1], [.4, .9], [1, 0]], rasp: [[0, 1], [.3, .7], [1, .8]] },
    { s: .45, hz: [[0, 190], [.2, 280], [1, 120]], mouth: [[0, AH], [.5, OW], [1, OO]], loud: [[0, 0], [.04, 1], [.5, .8], [1, 0]], rasp: [[0, .8], [1, 1]] },
  ],
  // wail: hit again in the air, and she bawls: up, round the bend and down
  wail: [
    { s: 1.6, hz: [[0, 150], [.15, 270], [.32, 350], [.45, 300], [.58, 340], [.75, 220], [1, 86]], mouth: [[0, M], [.1, AH], [.4, EE], [.55, AH], [.78, OW], [1, OO]], loud: [[0, 0], [.05, .8], [.3, 1], [.7, .9], [1, 0]], rasp: [[0, .5], [.4, .4], [.7, .8], [1, 1]] },
  ],
  // yowl: enough. A roar.
  yowl: [
    { s: 1.35, hz: [[0, 120], [.12, 215], [.5, 190], [.65, 205], [1, 92]], mouth: [[0, OW], [.15, AH], [.6, AH], [.8, OW], [1, OO]], loud: [[0, 0], [.04, 1], [.65, 1], [1, 0]], rasp: [[0, 1], [.3, .85], [1, 1]] },
  ],
  // trill: the chuffing she makes on her way over to lie down
  trill: [
    { s: .7, hz: [[0, 104], [1, 128]], mouth: [[0, OO], [.5, OW], [1, OO]], loud: [[0, 0], [.1, .8], [.8, 1], [1, 0]], rasp: [[0, .6], [1, .6]], roll: 7 },
  ],
});
export const BEAR_CALLS = Object.freeze(Object.keys(CALLS));
function along(line, t) {
  let i = 1;
  while (i < line.length - 1 && t > line[i][0]) i++;
  const [a, x] = line[i - 1], [b, y] = line[i], k = Math.max(0, Math.min(1, (t - a) / (b - a)));
  return x + (y - x) * k * k * (3 - 2 * k);
}
// One call as samples, its loudest at 1. No two the same: each is a little off the last in pitch and in length.
export function bearCall(say, rate = 44100, random = Math.random) {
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
