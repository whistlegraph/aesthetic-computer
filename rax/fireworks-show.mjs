// 🎆 The picture of the fireworks (fireworks.mjs): the rockets in their
// holders on the rail, the batteries on the deck, a fuse burning down, a
// charge on its way up, and the stars of a burst. All of it is read off the
// tick a fuse was lit at, so a replay or a dropped frame shows the same sky.
import { HZ } from './world.mjs';
import { model, tint, rgb } from './paint.mjs';
import { band } from './stone-plug.mjs';
import { rocketCloud, EXHAUST, GLARE, SOOT } from './rocket-fire.mjs';
import { FIREWORK, SITES, TUBES, INKS, fuseEnd, shellsOf, shellAt, starAt, siteTicks, fuseLit } from './fireworks.mjs';

const TURN = Math.PI * 2;
const hash = n => { const s = Math.sin(n * 12.9898 + 4.137) * 43758.5453; return s - Math.floor(s); };
const smooth = t => { t = Math.max(0, Math.min(1, t)); return t * t * (3 - 2 * t); };
const ring = (y, r, x = 0, z = 0, n = 8) => Array.from({ length: n }, (_, i) => [x + r * Math.sin(i * TURN / n), y, z + r * Math.cos(i * TURN / n)]);
const SIZE = 1.6; // (a rocket is drawn this many times the size its mesh is made at)
const WOOD = 0xc9a26b, STEEL = 0x39404d, CORD = 0xe6dcc0, HOT = 0xfffbe6;

// A rocket: a paper case in its site's colour on a stick. Its middle is the origin and it points up.
const rockets = new Map();
const rocket = ink => rockets.get(ink) || rockets.set(ink, model(({ quad, tri }) => {
  band(quad, ring(-.7, .009, 0, .035, 4), ring(-.1, .009, 0, .035, 4), WOOD);
  const stripes = [[-.2, ink], [-.08, 0xfff4dc], [-.02, ink], [.1, 0xfff4dc], [.16, ink]];
  let last = ring(-.2, 0);
  for (const [y, paper] of stripes) { const next = ring(y, .05); band(quad, last, next, i => tint(paper, .7 + .3 * Math.cos(i * TURN / 8 - .8))); last = next; }
  for (const [i, p] of last.entries()) tri(p, last[(i + 1) % 8], [0, .34, 0], [0xffc93a, 0xffc93a, 0xff5a36]);
})).get(ink);
// The holder: a pipe strapped inside the rail, the stick standing in it.
const holder = model(({ quad }) => {
  band(quad, ring(-.55, .026, 0, .05, 6), ring(-.02, .026, 0, .05, 6), i => tint(STEEL, .7 + .3 * Math.cos(i)));
  for (const y of [-.5, -.12]) band(quad, ring(y, .04, 0, .06, 6), ring(y + .035, .04, 0, .06, 6), 0x1c2028);
});
// A battery: nine card tubes in a crate, leaning out to sea. Its origin is on the deck.
const battery = model(({ quad, tri }) => {
  const box = (x0, x1, y0, y1, z0, z1, ink) => {
    const p = (x, y, z) => [x, y, z];
    quad(p(x0, y0, z0), p(x1, y0, z0), p(x1, y1, z0), p(x0, y1, z0), tint(ink, .8)); quad(p(x0, y0, z1), p(x1, y0, z1), p(x1, y1, z1), p(x0, y1, z1), tint(ink, .6));
    quad(p(x0, y0, z0), p(x0, y0, z1), p(x0, y1, z1), p(x0, y1, z0), tint(ink, .7)); quad(p(x1, y0, z0), p(x1, y0, z1), p(x1, y1, z1), p(x1, y1, z0), tint(ink, .9));
    quad(p(x0, y1, z0), p(x1, y1, z0), p(x1, y1, z1), p(x0, y1, z1), ink);
  };
  box(-.36, .36, 0, .14, -.28, .28, 0x4a3628);
  for (let n = 0; n < TUBES; n++) {
    const x = (n % 3 - 1) * .2, z = (Math.floor(n / 3) - 1) * .16, ink = INKS[(n * 3 + 1) % INKS.length];
    const foot = ring(.14, .07, x, z), mid = ring(.3, .07, x, z + .02), lip = ring(.5, .07, x, z + .045);
    band(quad, foot, mid, i => tint(ink, .65 + .35 * Math.cos(i * TURN / 8 - .8)));
    band(quad, mid, lip, i => tint(0xfff4dc, .65 + .35 * Math.cos(i * TURN / 8 - .8)));
    for (const [i, p] of lip.entries()) tri(p, lip[(i + 1) % 8], [x, .44, z + .04], 0x15131a);
  }
});

// A cord from `a` to `b`, sagging, of which the part from `burnt` (0 to 1, measured from `a`) on is left.
function cord({ quad }, a, b, burnt, sag = .1) {
  const point = t => [a[0] + (b[0] - a[0]) * t, a[1] + (b[1] - a[1]) * t - 4 * sag * t * (1 - t), a[2] + (b[2] - a[2]) * t];
  for (let k = 0; k < 6; k++) {
    const t0 = Math.max(burnt, k / 6), t1 = (k + 1) / 6;
    if (t0 >= t1) continue;
    const p = point(t0), q = point(t1), ink = k ? CORD : 0x5a4a3a;
    for (const [u, w] of [[.008, 0], [0, .008]]) quad([p[0] - w, p[1] - u, p[2] - w], [q[0] - w, q[1] - u, q[2] - w], [q[0] + w, q[1] + u, q[2] + w], [p[0] + w, p[1] + u, p[2] + w], ink);
  }
  return point(burnt);
}
// Where a site's fuse runs from (the hand's end) to (the charge).
function fuseRun(s) {
  const f = fuseEnd(s), to = s.kind === 'rocket' ? [s.x, s.y + .3, s.z] : [s.x - s.out[0] * .29, s.y + .15, s.z - s.out[1] * .29];
  return [[f.x, f.y, f.z], to];
}

// A small bright sliver across the line of sight, from `p` back to `q`, `w` wide at `p`.
function sliver(tri, f, p, q, w, inks) {
  const dx = p[0] - q[0], dy = p[1] - q[1], dz = p[2] - q[2];
  let nx = dy * f[2] - dz * f[1], ny = dz * f[0] - dx * f[2], nz = dx * f[1] - dy * f[0];
  const len = Math.hypot(nx, ny, nz);
  if (len < 1e-5) return;
  nx *= w / len; ny *= w / len; nz *= w / len;
  tri([p[0] + nx, p[1] + ny, p[2] + nz], [p[0] - nx, p[1] - ny, p[2] - nz], q, inks);
}
// A spark seen from any side: a diamond in the picture's own plane.
function spark(tri, cam, p, w, ink) {
  const r = cam.right, u = cam.up;
  const a = [p[0] + r[0] * w, p[1] + r[1] * w, p[2] + r[2] * w], b = [p[0] - r[0] * w, p[1] - r[1] * w, p[2] - r[2] * w];
  tri(a, [p[0] + u[0] * w, p[1] + u[1] * w, p[2] + u[2] * w], b, ink);
  tri(a, [p[0] - u[0] * w, p[1] - u[1] * w, p[2] - u[2] * w], b, ink);
}
const wide = (eye, p, k) => Math.max(.035, Math.hypot(p[0] - eye.x, p[1] - eye.y, p[2] - eye.z) * k);

export function drawFireworks({ rows, tick, eye, camera, draw, clouds, volumes, cheap, still }) {
  if (!rows) return;
  const f = camera.forward, frame = still ? 0 : Math.floor(tick * 30 / HZ);
  const puff = clouds && ((kind, life, alpha, x, y, z, r, roll) => {
    const far = (x - eye.x) * f[0] + (y - eye.y) * f[1] + (z - eye.z) * f[2], weight = alpha * smooth((far / r - .25) / 1.1);
    if (far > .12 && weight >= .025) clouds.push([far, rocketCloud(kind, life, weight, 0), x, y, z, r, roll]);
  });
  for (const s of SITES) {
    const lit = fuseLit(rows, s.id), age = lit === null ? -1 : (tick - lit) / HZ, live = age >= 0 && age * HZ < siteTicks(s);
    const shells = live ? shellsOf(s, lit) : null, ink = INKS[s.id % INKS.length];
    if (s.kind === 'rocket') {
      draw(holder, s.x, s.y, s.z, s.yaw, 0, 1, 0, false);
      if (!live || age < FIREWORK.fuse) draw(rocket(ink), s.x, s.y + .62, s.z, s.yaw, 0, SIZE, 0, false);
    } else draw(battery, s.x, s.y, s.z, s.yaw, 0, 1, 0, false);
    // The fuse, whole or burning.
    if (!live || age < FIREWORK.fuse) {
      const [a, b] = fuseRun(s), burnt = live ? age / FIREWORK.fuse : 0;
      let at;
      draw(model(mesh => {
        at = cord(mesh, a, b, burnt, s.kind === 'rocket' ? .12 : .05);
        if (live) for (let k = 0; k < 7; k++) {
          const w = hash(k * 2.7 + frame) * TURN, h = hash(k * 5.1 + frame), r = .03 + .09 * hash(k + frame * 1.3);
          sliver(mesh.tri, f, [at[0] + Math.sin(w) * r, at[1] + (h - .3) * r * 2, at[2] + Math.cos(w) * r], at, .012, [HOT, 0xffd257, 0xff7a1c]);
        }
      }), 0, 0, 0, 0, 0, 1, 0, false);
      if (live && volumes) {
        volumes.point(at, FIREWORK.glow, [1, .62, .2], .5 + .2 * hash(frame));
        volumes.glint(at, .5, [1, .7, .3], .5);
      }
      if (live && puff && !cheap) puff(EXHAUST, .5, .3, at[0], at[1] + .12, at[2], .12, frame);
    }
    for (const shell of shells || []) {
      const t = age - shell.go;
      if (t < 0) continue;
      if (t < shell.rise) rising(shell, t, ink);
      else burst(shell, t - shell.rise);
    }
  }

  function rising(shell, t, ink) {
    const p = shellAt(shell, t), q = shellAt(shell, Math.max(0, t - .03));
    const d = [p[0] - q[0], p[1] - q[1], p[2] - q[2]], len = Math.hypot(...d) || 1;
    if (shell.rocket) draw(rocket(ink), p[0], p[1], p[2], Math.atan2(d[0], d[2]), Math.acos(Math.max(-1, Math.min(1, d[1] / len))), SIZE, 0, false);
    const tail = shell.rocket ? [p[0] - d[0] / len * .34, p[1] - d[1] / len * .34, p[2] - d[2] / len * .34] : p;
    draw(model(({ tri }) => {
      const w = wide(eye, p, shell.rocket ? .008 : .012);
      spark(tri, camera, tail, w * 1.6, HOT);
      // Sparks shed along the way it came, each a little off the line and falling.
      for (let k = 1; k <= (cheap ? 8 : 18); k++) {
        const back = k * .035, was = t - back;
        if (was < 0) break;
        const o = shellAt(shell, was), j = k * 1.9 + Math.floor(was * 30), drop = back * back * 3;
        const at = [o[0] + (hash(j) - .5) * back * 2.4, o[1] - drop - (shell.rocket ? .22 : 0), o[2] + (hash(j + .5) - .5) * back * 2.4];
        sliver(tri, f, at, [at[0], at[1] + .2 + back * .8, at[2]], w * .7 * (1 - k / 22), [k < 4 ? HOT : 0xffd257, 0xffb13a, 0xff5a1c]);
      }
    }), 0, 0, 0, 0, 0, 1, 0, false);
    if (volumes) volumes.glint(tail, 1.1, [1, .55, .16], .6);
    if (puff && shell.rocket && !still) for (let k = 0; k < (cheap ? 3 : 7); k++) {
      const was = t - .08 - k * .16;
      if (was < 0) break;
      const o = shellAt(shell, was), life = (t - was) / 1.3;
      puff(EXHAUST, life, .3 * (1 - life) ** 2, o[0], o[1] - .2, o[2], .25 + .7 * life, shell.seed + k);
    }
  }

  function burst(shell, age) {
    const at = shell.at, crackle = shell.style === 'crackle', thick = shell.style === 'palm' ? 1.9 : 1;
    if (age > shell.life) return;
    if (!still && age < .16 && puff) puff(GLARE, 0, .9 * (1 - age / .16) ** 2, at[0], at[1], at[2], 7, 0);
    if (volumes) {
      const glow = rgb(shell.ink);
      if (age < .7) volumes.point(at, 46, glow, 1.3 * (1 - age / .7) ** 2);
      volumes.glint(at, 4 + 14 * smooth(age / .5), glow, .55 * (1 - age / shell.life));
    }
    const step = cheap ? 2 : 1, lamps = Math.max(1, Math.round(shell.stars / 26));
    const mesh = model(({ tri }) => {
      for (let i = 0; i < shell.stars; i += step) {
        const s = starAt(shell, i, age);
        if (!s) continue;
        // They gutter at the end; a crackling star breaks into white pops.
        const pop = crackle && s.t > .5;
        if (!still && (pop ? hash(i * 3.3 + frame) < .55 : s.t > .72 && hash(i * 3.3 + frame) < (s.t - .72) * 2.6)) continue;
        const p = [s.x, s.y, s.z], w = wide(eye, p, .011) * thick * (1 - .45 * s.t);
        const was = starAt(shell, i, Math.max(0, age - shell.tail * (.35 + .65 * (1 - s.t))));
        const hot = pop || s.t < .22 ? HOT : s.ink;
        if (was) sliver(tri, f, p, [was.x, was.y, was.z], w, [hot, s.ink, tint(s.ink, .4)]);
        spark(tri, camera, p, pop ? w * 1.7 : w * 1.3, hot);
        if (volumes && !cheap && i % lamps === 0) volumes.glint(p, 2.2, rgb(s.ink), .7 * (1 - s.t));
      }
    });
    if (mesh.length) draw(mesh, 0, 0, 0, 0, 0, 1, 0, false);
    // The smoke it leaves, drifting.
    if (puff && !cheap && !still) for (let k = 0; k < 5; k++) {
      const life = age / (shell.life + 1), w = k * 2.4 + shell.seed, r = 2 + 5 * smooth(age / 1.2);
      puff(SOOT, .3 + .6 * life, .09 * smooth((age - .5) / .8) * (1 - life), at[0] + Math.sin(w) * r * .6 + age * .8, at[1] + Math.cos(w * 1.7) * r * .4 - age * .5, at[2] + Math.cos(w) * r * .6, 2.5 + 2.5 * life, w);
    }
  }
}
