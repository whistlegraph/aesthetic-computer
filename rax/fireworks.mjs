// 🎆 New Year's fireworks on the bowl (2026-12-31, @jeffrey: "can we add
// launchable fireworks to the rax bowl for new years … and rockets with
// fuses we can light"): ten rockets stand in holders on the walkway's rail
// and two mortar batteries sit on its deck. A hand lights a fuse, the fuse
// burns down, and the charge goes up and bursts over the bowl.
//
// A fuse is told once, by the tick it was lit at. The burn, the climb and
// every star of the burst are functions of that tick, so every page draws
// the same show and nothing but the lit tick goes over the wire.
import { HZ } from './world.mjs';
import { WALK } from './bowl-walk.mjs';

const TURN = Math.PI * 2, DEG = Math.PI / 180;
const hash = n => { const s = Math.sin(n * 12.9898 + 4.137) * 43758.5453; return s - Math.floor(s); };

// `fuse`: seconds a fuse burns. `rest`: seconds after the last burst before a
// site is loaded again. A hand within `near` of a fuse lights it; out to
// `reach` it does if the body is turned toward it (`look`, a cosine).
export const FIREWORK = Object.freeze({ fuse: 2.6, rest: 6, near: 1.25, reach: 1.9, look: .35, glow: 3.6 });

// They are lit from the last days of the year to the second of January (UTC).
export function fireworkSeason(ms) {
  const d = new Date(ms), m = d.getUTCMonth(), day = d.getUTCDate();
  return (m === 11 && day >= 30) || (m === 0 && day <= 2);
}

// Rockets about every tenth of the way round the rail, clear of the bells and
// of the piano's voice panel. A battery is on the deck against the rail, on
// the side with no piano.
function site(id, kind, degrees) {
  const yaw = degrees * DEG, sx = Math.sin(yaw), cz = Math.cos(yaw), r = kind === 'rocket' ? WALK.railAt - .1 : WALK.railAt - .5;
  return Object.freeze({ id, kind, yaw, out: Object.freeze([sx, cz]), x: sx * r, y: kind === 'rocket' ? WALK.y + WALK.rail : WALK.y, z: cz * r });
}
export const SITES = Object.freeze([
  ...[0, 36, 66, 108, 144, 180, 216, 252, 288, 324].map((degrees, k) => site(k, 'rocket', degrees)),
  site(10, 'battery', 54), site(11, 'battery', 126),
]);
// Seconds after its fuse is out that each tube of a battery fires: the last three go together.
const VOLLEY = Object.freeze([0, .8, 1.6, 2.3, 3, 3.6, 4.3, 4.3, 4.3]);
export const TUBES = VOLLEY.length;

// The end of a fuse, where the hand comes to it and where it burns.
export function fuseEnd(s) {
  const back = s.kind === 'rocket' ? .34 : .46, up = s.kind === 'rocket' ? -.2 : .2;
  return { x: s.x - s.out[0] * back, y: s.y + up, z: s.z - s.out[1] * back };
}

export const STYLES = Object.freeze(['peony', 'ring', 'willow', 'palm', 'crackle', 'double']);
// `stars`, their `speed` (m/s), the air's `drag`, how they `fall` (m/s²) and how long they burn (s).
const STYLE = Object.freeze({
  peony: { stars: 84, speed: 54, drag: 2.3, fall: 4, life: 2.1, tail: .09 },
  ring: { stars: 44, speed: 50, drag: 2.2, fall: 3, life: 2, tail: .07 },
  willow: { stars: 60, speed: 36, drag: 1.5, fall: 8, life: 3.6, tail: .42 },
  palm: { stars: 16, speed: 58, drag: 1.9, fall: 9, life: 2.8, tail: .5 },
  crackle: { stars: 72, speed: 44, drag: 2.6, fall: 3.5, life: 2.4, tail: .05 },
  double: { stars: 88, speed: 56, drag: 2.3, fall: 3.8, life: 2.2, tail: .09 },
});
export const INKS = Object.freeze([0xff3b4e, 0x35e88a, 0x4f9dff, 0xffc93a, 0xff6fe0, 0x9a7bff, 0x4ff2f0, 0xff8a2a]);
const GOLD = 0xffc266;

// Every charge a site sends up when it is lit at `lit`: when it leaves (`go`,
// seconds after the lighting), how long it climbs (`rise`), where from and to.
export function shellsOf(s, lit) {
  const rocket = s.kind === 'rocket', seed = lit * .6180339 + s.id * 7.31;
  return Array.from({ length: rocket ? 1 : TUBES }, (_, n) => {
    const k = seed + n * 3.17, h = hash(k), lean = (rocket ? .03 : .12) + (rocket ? .14 : .2) * hash(k + .2), way = rocket ? hash(k + .4) * TURN : Math.PI + (hash(k + .4) - .5) * 2.2;
    // A rocket goes nearly straight up, any way it likes. A battery throws in over the court, so its bursts stand over the bowl.
    const ox = s.out[0] * Math.cos(way) + s.out[1] * Math.sin(way), oz = s.out[1] * Math.cos(way) - s.out[0] * Math.sin(way);
    const tall = rocket ? 34 + 14 * h : 50 + 22 * h, rise = rocket ? 1.45 + .35 * h : 1.9 + .5 * h;
    const from = rocket ? [s.x, s.y + .62, s.z] : [s.x + s.out[1] * (n % 3 - 1) * .2 + s.out[0] * (Math.floor(n / 3) - 1) * .16, s.y + .5, s.z - s.out[0] * (n % 3 - 1) * .2 + s.out[1] * (Math.floor(n / 3) - 1) * .16];
    const style = STYLES[Math.floor(hash(k + .6) * STYLES.length)], ink = style === 'willow' ? GOLD : INKS[Math.floor(hash(k + .8) * INKS.length)];
    return { n, rocket, seed: k, go: FIREWORK.fuse + (rocket ? 0 : VOLLEY[n]), rise, from,
      at: [from[0] + ox * tall * Math.tan(lean), from[1] + tall, from[2] + oz * tall * Math.tan(lean)],
      style, ink, ink2: INKS[Math.floor(hash(k + .9) * INKS.length)], ...STYLE[style] };
  });
}
// Where a charge is `t` seconds after it left: quick off the rail and slow at the top. A rocket winds a little as it goes.
export function shellAt(shell, t) {
  const u = Math.max(0, Math.min(1, t / shell.rise)), e = 1 - (1 - u) ** 2, wind = shell.rocket ? .22 * u * (1 - u) * 4 : 0, a = shell.seed + t * 9;
  return [shell.from[0] + (shell.at[0] - shell.from[0]) * e + Math.sin(a) * wind,
    shell.from[1] + (shell.at[1] - shell.from[1]) * e,
    shell.from[2] + (shell.at[2] - shell.from[2]) * e + Math.cos(a) * wind];
}
// Which way star `i` is thrown, and how hard (a share of the style's speed).
function thrown(shell, i) {
  const { stars, style, seed } = shell, turn = i * 2.39996 + seed;
  if (style === 'ring') { // one circle, tipped
    const a = i * TURN / stars, tip = .5 + hash(seed + .1) * .8, c = Math.cos(tip), s = Math.sin(tip), spin = seed * 5;
    const x = Math.cos(a), y = Math.sin(a) * s, z = Math.sin(a) * c;
    return [x * Math.cos(spin) + z * Math.sin(spin), y, z * Math.cos(spin) - x * Math.sin(spin), 1];
  }
  if (style === 'palm') { // a few thick arms, upward
    const y = .25 + .7 * hash(seed + i), r = Math.sqrt(1 - y * y);
    return [Math.cos(turn) * r, y, Math.sin(turn) * r, .8 + .2 * hash(seed + i * 1.7)];
  }
  const y = 1 - 2 * (i + .5) / stars, r = Math.sqrt(1 - y * y);
  const hard = style === 'double' && i % 2 ? .52 : style === 'willow' ? .7 + .3 * hash(seed + i * 1.3) : .94 + .06 * hash(seed + i * 1.3);
  return [Math.cos(turn) * r, y, Math.sin(turn) * r, hard];
}
// Star `i` of a burst, `age` seconds after it: thrown out, held by the air and falling. Null once it is burnt out.
export function starAt(shell, i, age) {
  const life = shell.life * (.72 + .28 * hash(shell.seed + i * 2.1));
  if (age < 0 || age >= life) return null;
  const [dx, dy, dz, hard] = thrown(shell, i), k = shell.drag, d = (1 - Math.exp(-k * age)) / k, v = shell.speed * hard;
  return { x: shell.at[0] + dx * v * d, y: shell.at[1] + dy * v * d - shell.fall * (age - d) / k, z: shell.at[2] + dz * v * d, t: age / life,
    ink: shell.style === 'double' && i % 2 ? shell.ink2 : shell.ink };
}

const ticks = seconds => Math.round(seconds * HZ);
// Ticks from the lighting until a site may be lit again.
export function siteTicks(s) {
  const last = s.kind === 'rocket' ? 2.2 + STYLE.willow.life : VOLLEY.at(-1) + 2.4 + STYLE.willow.life;
  return ticks(FIREWORK.fuse + last + FIREWORK.rest);
}
// On the wire: [site, tick lit].
export const fuseLit = (rows, n) => rows?.find(r => r[0] === n)?.[1] ?? null;
export const fuseReady = (rows, n, tick) => { const lit = fuseLit(rows, n); return lit === null || tick - lit >= siteTicks(SITES[n]); };

// The site whose fuse a body on the deck can light: the nearest within reach. -1 for none.
export function fuseNear(p, dir) {
  let best = -1, near = FIREWORK.reach;
  if (!p || !(p.y - WALK.y > .7 && p.y - WALK.y < 2.6)) return -1;
  for (const s of SITES) {
    const f = fuseEnd(s), x = f.x - p.x, z = f.z - p.z, d = Math.hypot(x, z);
    if (d >= near || (d > FIREWORK.near && (x * dir.x + z * dir.z) / d < FIREWORK.look)) continue;
    near = d; best = s.id;
  }
  return best;
}

// What is heard of the show between two ticks (`from` exclusive): the fuse
// catching, each charge leaving, each burst. `at` is where it sounds from.
export function fireworkCues(rows, from, to) {
  const cues = [];
  for (const [n, lit] of rows || []) {
    const s = SITES[n];
    if (!s) continue;
    const say = (kind, tick, at, shell) => { if (tick > from && tick <= to) cues.push({ kind, tick, site: n, at: { x: at[0], y: at[1], z: at[2] }, shell }); };
    const f = fuseEnd(s);
    say('fuse', lit, [f.x, f.y, f.z]);
    for (const shell of shellsOf(s, lit)) {
      say('lift', lit + ticks(shell.go), shell.from, shell);
      say('burst', lit + ticks(shell.go + shell.rise), shell.at, shell);
    }
  }
  return cues.sort((a, b) => a.tick - b.tick);
}

// The room's side: which fuses are lit, and who may light one.
export class Fireworks {
  lit = new Map(); // site → tick lit
  // A hand at a fuse. True when the press was taken, lit or not: a hand on a burning fuse does nothing else.
  light(match, p, dir) {
    const n = fuseNear(p, dir);
    if (n < 0) return false;
    const was = this.lit.get(n);
    if (was !== undefined && match.tick - was < siteTicks(SITES[n])) return true;
    this.lit.set(n, match.tick);
    const f = fuseEnd(SITES[n]);
    match.emit('fuse', { seat: p.seat, site: n, at: { x: f.x, y: f.y, z: f.z } });
    return true;
  }
  // Each charge leaving is a fright to whoever is near (raxbear.mjs FRIGHT).
  step(match) {
    for (const [n, lit] of this.lit) {
      const s = SITES[n], age = match.tick - lit;
      if (age >= siteTicks(s)) { this.lit.delete(n); continue; }
      for (const shell of age >= ticks(FIREWORK.fuse) ? shellsOf(s, lit) : []) if (age === ticks(shell.go)) match.scareCat?.({ x: shell.from[0], y: shell.from[1], z: shell.from[2] }, 'launch');
    }
  }
  snapshot() { return [...this.lit]; }
}
