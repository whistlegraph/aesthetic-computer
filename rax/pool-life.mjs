// 🐟 The pool's wildlife (2026-12-19, @jeffrey: "can we work on some kidlisp fish
// / wildlife … that could appear and swim around in the pool … with the big
// waves"). Each animal is an object KidLisp program, as anything built in the
// room is (objects.mjs): it swims in place on `time`, facing +z, round a centre
// `mid` above its own ground. Where each one is comes from the wave's own clock
// (bowl-ship.mjs `wash`) and nothing else, as the dye's colour does, so every
// screen, a late join and a recording see the same animals with no events sent.
//
// A visit: they come over the lip on the breaker as the bowl fills, swim the
// thirty seconds the clock counts, and at the bell go round and down the drain.
import { sourceGeometry, sourceFrame } from './object-language.mjs';
import { objectLight } from './object-compiler.mjs';
import { setSkin, finishTag, SKIN_FLOATS, SMOOTH_SURFACE, GLOSS_SURFACE, SCALE_SURFACE, HIDE_SURFACE, SHELL_SURFACE, JELLY_SURFACE, FIN_SURFACE } from './skin.mjs';
import { FULL_AT, DRAIN_AT, WASH_END, DRAIN_RADIUS, bowlSurface } from './bowl-ship.mjs';
import { bowlHeight } from './skate-bowl.mjs';
import { WALK } from './bowl-walk.mjs';

// (Units are metres. `big` is how large each is drawn against how it is written: near life size (2026-12-20, @jeffrey: "make them smaller").
// The dyed sheet over the court is nearly opaque from above, so they keep to the surface, backs and fins through it, and jump.)
// `wear` is its skin (pool-shader.mjs): what its body is made of, what its thin parts are, and any ink that is something else.
// An animal with none keeps the finishes its program names.
export const POOL_LIFE = {
  goldfish: { mid: .4, big: 1, wear: { body: 'scale', fin: 'fin' }, source: `; Goldfish
(let wag (* .5 (sin (* time 9))))
(move 0 .4 0
  (material gloss)
  (ink 255 132 24)
  (scale .62 1 1.5 (orb 0 0 0 .2 6))
  (ink 255 190 70)
  (scale .5 .7 1 (orb 0 -.03 .12 .17 6))
  ; The tail swings from the root, and its two lobes after it.
  (move 0 0 -.26
    (rotate y wag
      (ink 255 96 20)
      (scale .5 .8 1 (orb 0 0 -.06 .1 5))
      (move 0 0 -.12
        (rotate y wag
          (ink 255 170 60)
          (rotate x .6 (slab -.012 -.02 -.26 .012 .1 0))
          (rotate x -.6 (slab -.012 -.1 -.26 .012 .02 0))))))
  (ink 255 170 60)
  (rotate x -.35 (slab -.012 .14 -.14 .012 .27 .08))
  (repeat 2 side
    (let sign (- (* side 2) 1))
    (move (* sign .11) -.07 .08
      (rotate z (* sign (+ .7 (* .35 (sin (* time 7)))))
        (slab -.01 -.16 -.05 .01 0 .05))))
  (repeat 2 side
    (let sign (- (* side 2) 1))
    (ink 255 255 255) (orb (* sign .095) .05 .2 .045 5)
    (ink 20 20 30) (orb (* sign .125) .05 .21 .022 4)))` },

  angelfish: { mid: .65, big: .9, wear: { body: 'scale', fin: 'fin' }, source: `; Angelfish
(let wag (* .4 (sin (* time 7))))
(move 0 .65 0
  (material gloss)
  (ink 245 240 225)
  (scale .32 1.25 1 (orb 0 0 0 .26 6))
  ; Three dark bars down the flat of the body.
  (ink 30 34 60)
  (slab -.088 -.27 .1 .088 .27 .15)
  (slab -.092 -.31 -.03 .092 .31 .03)
  (slab -.07 -.24 -.17 .07 .24 -.12)
  (ink 255 214 80)
  (rotate x -.5 (slab -.012 .22 -.2 .012 .62 -.02))
  (rotate x .5 (slab -.012 -.62 -.2 .012 -.22 -.02))
  (move 0 0 -.24
    (rotate y wag
      (rotate x .45 (slab -.012 -.02 -.22 .012 .1 0))
      (rotate x -.45 (slab -.012 -.1 -.22 .012 .02 0))))
  (ink 245 240 225)
  (repeat 2 side
    (let sign (- (* side 2) 1))
    (move (* sign .06) -.2 .1
      (rotate x (+ .5 (* .2 (sin (* time 5))))
        (slab -.008 -.42 -.02 .008 0 .02))))
  (repeat 2 side
    (let sign (- (* side 2) 1))
    (ink 255 120 40) (orb (* sign .07) .06 .19 .04 5)
    (ink 15 15 25) (orb (* sign .09) .06 .2 .02 4)))` },

  minnow: { mid: .3, big: 1.1, wear: { body: 'scale', fin: 'fin' }, source: `; Minnow
(let wag (* .6 (sin (* time 13))))
(move 0 .3 0
  (material iridescent)
  (ink 120 235 255)
  (scale .5 .62 1.7 (orb 0 0 0 .15 6))
  (material plain)
  (ink 255 80 150)
  (slab -.066 -.012 -.13 .066 .012 .15)
  (move 0 0 -.24
    (rotate y wag
      (ink 190 245 255)
      (rotate x .5 (slab -.01 -.02 -.17 .01 .07 0))
      (rotate x -.5 (slab -.01 -.07 -.17 .01 .02 0))))
  (repeat 2 side
    (let sign (- (* side 2) 1))
    (ink 15 20 40) (orb (* sign .06) .02 .17 .024 4)))` },

  turtle: { mid: .65, big: .85, wear: { body: 'hide', fin: 'hide', inks: { '46,132,88': 'shell', '122,196,110': 'shell' } }, source: `; Sea turtle
(let stroke (sin (* time 2.4)))
(move 0 .65 0
  (ink 46 132 88)
  (scale 1 .42 1.2 (orb 0 0 0 .5 8))
  ; Lighter scutes along the top of the shell.
  (ink 122 196 110)
  (scale 1 .34 1 (orb 0 .12 0 .34 6))
  (repeat 2 side
    (let sign (- (* side 2) 1))
    (scale 1 .3 1 (orb (* sign .26) .2 .18 .14 5))
    (scale 1 .3 1 (orb (* sign .26) .2 -.2 .14 5)))
  (ink 244 226 160)
  (slab -.34 -.2 -.44 .34 -.14 .44)
  (ink 96 170 112)
  (move 0 .02 .62
    (rotate x (* .12 stroke)
      (scale .8 .7 1.1 (orb 0 0 .1 .2 6))
      (ink 20 28 30)
      (orb .12 .05 .2 .035 4) (orb -.12 .05 .2 .035 4)))
  ; Long front flippers row together. The short back pair steer.
  (ink 96 170 112)
  (repeat 2 side
    (let sign (- (* side 2) 1))
    (move (* sign .42) -.04 .3
      (rotate z (* sign .55 stroke)
        (rotate y (* sign (+ .5 (* .35 stroke)))
          (move (* sign .42) 0 0 (scale 1 .16 .42 (orb 0 0 0 .44 6))))))
    (move (* sign .34) -.06 -.46
      (rotate y (* sign (- -.6 (* .3 stroke)))
        (move (* sign .2) 0 0 (scale 1 .2 .6 (orb 0 0 0 .22 5))))))
  (move 0 -.04 -.6 (scale .5 .4 1.4 (orb 0 0 0 .1 4))))` },

  jellyfish: { mid: 1, big: .85, wear: { body: 'jelly', fin: 'jelly' }, source: `; Jellyfish
(let beat (sin (* time 2.2)))
(move 0 1 0
  (material iridescent)
  (ink 255 150 220)
  (scale 1 .68 1 (orb 0 .1 0 .46 8))
  ; The bell's edge is a frill of eight flaps that close as it pushes.
  (ink 255 110 200)
  (repeat 8 i
    (rotate y (+ .39 (* i .7853982))
      (move .4 .02 0
        (rotate z (+ -.45 (* .4 beat))
          (slab -.02 -.2 -.15 .02 0 .15)))))
  (material emissive)
  (ink 255 235 250)
  (scale 1 .5 1 (orb 0 .14 0 .2 6))
  ; Eight tentacles in a ring, each trailing in two joints.
  (material plain)
  (repeat 8 i
    (rotate y (* i .7853982)
      (move .3 -.08 0
        (rotate z (+ -.1 (* .22 (sin (+ (* time 2.2) (* i 1.3)))))
          (ink 255 180 235)
          (capsule 0 0 0 0 -.38 0 .05 3)
          (move 0 -.38 0
            (rotate z (* .4 (sin (+ (* time 2.2) (* i 1.3) -1.2)))
              (ink 190 130 255)
              (capsule 0 0 0 0 -.42 0 .035 3)))))))
  (repeat 3 i
    (rotate y (* i 2.0944)
      (move .08 -.05 0
        (rotate z (* .2 (sin (+ (* time 1.6) i)))
          (ink 255 255 255)
          (capsule 0 0 0 0 -.6 0 .06 3))))))` },

  dolphin: { mid: .7, big: .9, wear: { body: 'hide', fin: 'hide' }, source: `; Dolphin
(let kick (sin (* time 6)))
(move 0 .7 0
  (material gloss)
  (ink 88 132 176)
  (scale .7 .78 2.1 (orb 0 0 0 .4 8))
  (ink 232 240 246)
  (scale .56 .5 1.8 (orb 0 -.12 .06 .36 6))
  (ink 88 132 176)
  (scale .7 .7 1 (orb 0 .04 .78 .24 6))
  (ink 110 150 190)
  (capsule 0 -.03 .9 0 -.05 1.24 .13 5)
  (ink 15 20 30)
  (orb .16 .06 .8 .04 4) (orb -.16 .06 .8 .04 4)
  (ink 70 108 150)
  (tri 0 .26 .18  0 .64 -.2  0 .26 -.34)
  (tri 0 .26 -.34  0 .64 -.2  0 .26 .18)
  (repeat 2 side
    (let sign (- (* side 2) 1))
    (move (* sign .24) -.16 .36
      (rotate z (* sign -.7)
        (rotate x .5 (slab -.02 -.46 -.12 .02 0 .12)))))
  ; The peduncle and the flukes beat up and down, not side to side.
  (move 0 0 -.7
    (rotate x (* .3 kick)
      (ink 88 132 176)
      (scale .55 .6 1.5 (orb 0 0 -.2 .22 6))
      (move 0 0 -.56
        (rotate x (* .45 kick)
          (ink 70 108 150)
          (tri 0 0 .1  .44 0 -.3  0 0 -.14)
          (tri 0 0 .1  0 0 -.14  -.44 0 -.3)
          (tri 0 0 .1  0 0 -.14  .44 0 -.3)
          (tri 0 0 .1  -.44 0 -.3  0 0 -.14))))))` },

  ray: { mid: 1, big: .9, wear: { body: 'hide', fin: 'hide' }, source: `; Manta ray
(let flap (sin (* time 2.6)))
(move 0 1 0
  (ink 40 52 86)
  (scale 1 .22 1.1 (orb 0 0 0 .52 8))
  (ink 226 236 244)
  (slab -.36 -.12 -.36 .36 -.09 .4)
  ; Each wing is two panels, the tip a beat behind the root.
  (repeat 2 side
    (let sign (- (* side 2) 1))
    (move (* sign .4) 0 0
      (rotate z (* sign .5 flap)
        (ink 40 52 86)
        (quad 0 .02 .5  (* sign .7) .02 .16  (* sign .7) .02 -.3  0 .02 -.46)
        (ink 226 236 244)
        (quad 0 0 -.46  (* sign .7) 0 -.3  (* sign .7) 0 .16  0 0 .5)
        (move (* sign .7) 0 0
          (rotate z (* sign .6 (sin (- (* time 2.6) .9)))
            (ink 62 78 122)
            (tri 0 .02 .16  (* sign .62) .02 -.2  0 .02 -.3)
            (ink 226 236 244)
            (tri 0 0 -.3  (* sign .62) 0 -.2  0 0 .16)))))
    (ink 40 52 86)
    (move (* sign .2) 0 .5 (rotate y (* sign -.3) (slab -.05 -.05 0 .05 .05 .24)))
    (ink 240 240 240) (orb (* sign .3) .06 .4 .04 4))
  (ink 40 52 86)
  (move 0 0 -.5
    (rotate y (* .25 (sin (* time 1.7)))
      (capsule 0 0 0 0 0 -.9 .04 3))))` },

  duck: { mid: .3, big: .9, source: `; Rubber duck
(let nod (* .12 (sin (* time 3.1))))
(move 0 .3 0 (rotate x (* .06 (sin (* time 2.3)))
  (material gloss)
  (ink 255 214 40)
  (scale 1 .8 1.3 (orb 0 .26 0 .34 8))
  (rotate x -.5 (slab -.06 .1 -.62 .06 .34 -.3))
  (repeat 2 side
    (let sign (- (* side 2) 1))
    (ink 255 196 30)
    (move (* sign .3) .3 -.04 (scale .3 .6 1 (orb 0 0 0 .24 6))))
  (move 0 .62 .26
    (rotate x nod
      (ink 255 214 40)
      (orb 0 0 0 .25 8)
      (ink 255 112 30)
      (scale 1 .4 1 (orb 0 -.06 .27 .14 6))
      (repeat 2 side
        (let sign (- (* side 2) 1))
        (ink 20 20 30) (orb (* sign .13) .08 .19 .04 5)
        (ink 255 255 255) (orb (* sign .14) .1 .21 .014 4))))))` },
};

// Compile each program once, on first use. (The compiler is the room's own.)
const shapes = new Map();
export function poolShape(kind) {
  let shape = shapes.get(kind);
  if (!shape) shapes.set(kind, shape = sourceGeometry({ name: kind, source: POOL_LIFE[kind].source }));
  return shape;
}

// 🎨 An animal as it is drawn: the program's own triangles, made smooth and given a skin.
// The program's inks are taken unlit. A round part (an orb, a wide capsule) has its corners' normals
// averaged and each triangle cut in four, once or twice over, the new corners pushed out on to the
// curve those normals describe; a flat part (a slab, a fin) is left as written. The light is then laid on corner by
// corner, so a body is shaded smoothly across its facets. Each triangle's skin and its place on
// it are found once, in the rest pose, and go with the part as it swims.
const UNLIT = { material: 'emissive' }, SURFACES = { scale: SCALE_SURFACE, hide: HIDE_SURFACE, shell: SHELL_SURFACE, jelly: JELLY_SURFACE, fin: FIN_SURFACE };
const CURVE = .7; // how far a new corner goes out to the curve
const lives = new Map();
function surfaceOf(wear, part, finish, ink) {
  if (finish === 'emissive') return SMOOTH_SURFACE;
  if (!wear) return finish ? finishTag(finish) : SMOOTH_SURFACE;
  if (part.long < .13) return GLOSS_SURFACE; // an eye
  return SURFACES[wear.inks?.[ink] || (part.thin ? wear.fin : wear.body)];
}
// Each welded corner's normal, summed from the faces round it (so a large face weighs more).
function cornerNormals(v, life) {
  const { group, normals } = life;
  normals.fill(0);
  for (let i = 0, c = 0; i < v.length; i += 18, c += 3) {
    const ax = v[i + 6] - v[i], ay = v[i + 7] - v[i + 1], az = v[i + 8] - v[i + 2], bx = v[i + 12] - v[i], by = v[i + 13] - v[i + 1], bz = v[i + 14] - v[i + 2];
    const nx = ay * bz - az * by, ny = az * bx - ax * bz, nz = ax * by - ay * bx;
    for (let k = 0; k < 3; k++) { const g = group[c + k] * 3; normals[g] += nx; normals[g + 1] += ny; normals[g + 2] += nz; }
  }
  // Neighbouring faces share the same welded normal.
  for (let i = 0; i < normals.length; i += 3) unit(normals, i);
}
const unit = (a, o) => { const l = Math.hypot(a[o], a[o + 1], a[o + 2]) || 1; a[o] /= l; a[o + 1] /= l; a[o + 2] /= l; };
// A triangle being cut, one record a depth: its corners (P), their normals (N) and inks (K), and the three corners made between them (MP, MN, MK).
const CUTS = Array.from({ length: 3 }, () => ({ P: new Float32Array(9), N: new Float32Array(9), K: new Float32Array(9), MP: new Float32Array(9), MN: new Float32Array(9), MK: new Float32Array(9) }));
// The corner between corners j and k: half way, then out towards the planes their normals lie on.
function between({ P, N, K, MP, MN, MK }, j, k, o) {
  j *= 3; k *= 3; o *= 3;
  let dj = 0, dk = 0;
  for (let a = 0; a < 3; a++) { MP[o + a] = (P[j + a] + P[k + a]) / 2; MN[o + a] = N[j + a] + N[k + a]; MK[o + a] = (K[j + a] + K[k + a]) / 2; }
  for (let a = 0; a < 3; a++) { dj += (MP[o + a] - P[j + a]) * N[j + a]; dk += (MP[o + a] - P[k + a]) * N[k + a]; }
  for (let a = 0; a < 3; a++) MP[o + a] -= CURVE * (dj * N[j + a] + dk * N[k + a]) / 2;
  unit(MN, o);
}
// Fill `life.out` from the program's frame `v`; in the rest pose, with `skin`, each triangle's place on its skin too.
function dress(life, v, skin) {
  const { out, parts, group, normals } = life, sun = objectLight;
  let o = 0, s = 0, part;
  const put = (P, Q, K, i) => {
    const lit = .5 + .5 * Math.max(0, (Q[i] * sun[0] + Q[i + 1] * sun[1] + Q[i + 2] * sun[2] + .35) / 1.35);
    out[o++] = P[i]; out[o++] = P[i + 1]; out[o++] = P[i + 2];
    out[o++] = K[i] * lit; out[o++] = K[i + 1] * lit; out[o++] = K[i + 2] * lit;
    if (!skin) return;
    const tag = part.surface;
    if (tag === SCALE_SURFACE || tag === HIDE_SURFACE) { skin[s++] = P[i + 2]; skin[s++] = Math.abs(Math.atan2(Q[i], Q[i + 1])) / Math.PI; }
    else if (tag === SHELL_SURFACE || tag === JELLY_SURFACE) { skin[s++] = P[i]; skin[s++] = P[i + 2]; }
    else if (tag === FIN_SURFACE) { skin[s++] = P[i + part.axes[0]]; skin[s++] = P[i + part.axes[1]]; }
    else { skin[s++] = 0; skin[s++] = 0; }
  };
  // One triangle in four, `cuts` times over.
  const cut = (depth, cuts) => {
    const at = CUTS[depth], { P, N, K, MP, MN, MK } = at;
    if (!cuts) {
      if (skin) skin[s++] = part.surface;
      put(P, N, K, 0); put(P, N, K, 3); put(P, N, K, 6);
      return;
    }
    between(at, 0, 1, 0); between(at, 1, 2, 1); between(at, 2, 0, 2);
    // The last four children can go straight to the output. No copying
    // positions, normals and colours into another level of scratch space.
    if (cuts === 1) {
      if (skin) skin[s++] = part.surface;
      put(P,N,K,0); put(MP,MN,MK,0); put(MP,MN,MK,6);
      if (skin) skin[s++] = part.surface;
      put(MP,MN,MK,0); put(P,N,K,3); put(MP,MN,MK,3);
      if (skin) skin[s++] = part.surface;
      put(MP,MN,MK,6); put(MP,MN,MK,3); put(P,N,K,6);
      if (skin) skin[s++] = part.surface;
      put(MP,MN,MK,0); put(MP,MN,MK,3); put(MP,MN,MK,6);
      return;
    }
    const next = CUTS[depth + 1];
    // (Each child's corners: a number is a corner of this triangle, a number from 3 one of the three made.)
    for (const child of QUARTERS) {
      for (let c = 0; c < 3; c++) {
        const made = child[c] >= 3, from = (made ? child[c] - 3 : child[c]) * 3;
        for (let a = 0; a < 3; a++) {
          next.P[c * 3 + a] = (made ? MP : P)[from + a]; next.N[c * 3 + a] = (made ? MN : N)[from + a]; next.K[c * 3 + a] = (made ? MK : K)[from + a];
        }
      }
      cut(depth + 1, cuts - 1);
    }
  };
  cornerNormals(v, life);
  const { P, N, K } = CUTS[0];
  for (part of parts) for (let i = part.start, c = part.start / 6; i < part.end; i += 18, c += 3) {
    for (let k = 0; k < 3; k++) for (let a = 0; a < 3; a++) { P[k * 3 + a] = v[i + k * 6 + a]; K[k * 3 + a] = v[i + k * 6 + 3 + a]; }
    if (part.cuts) for (let k = 0; k < 3; k++) for (let a = 0; a < 3; a++) N[k * 3 + a] = normals[group[c + k] * 3 + a];
    else {
      // A flat face: the one normal at all three corners.
      const ax = P[3] - P[0], ay = P[4] - P[1], az = P[5] - P[2], bx = P[6] - P[0], by = P[7] - P[1], bz = P[8] - P[2];
      N[0] = ay * bz - az * by; N[1] = az * bx - ax * bz; N[2] = ax * by - ay * bx;
      unit(N, 0);
      N[3] = N[6] = N[0]; N[4] = N[7] = N[1]; N[5] = N[8] = N[2];
    }
    cut(0, part.cuts);
  }
}
const QUARTERS = [[0, 3, 5], [3, 1, 4], [5, 4, 2], [3, 4, 5]];
function lifeOf(kind) {
  let life = lives.get(kind);
  if (life) return life;
  const shape = poolShape(kind), frame = sourceFrame(shape, 0, true, UNLIT), v = frame.vertices, { wear, big } = POOL_LIFE[kind];
  const group = new Int32Array(v.length / 6), parts = [];
  let groups = 0;
  frame.ranges.forEach(([start, end], n) => {
    const seen = new Map(), lo = [Infinity, Infinity, Infinity], hi = [-Infinity, -Infinity, -Infinity];
    for (let i = start; i < end; i += 6) {
      const key = Math.round(v[i] * 2e3) + ',' + Math.round(v[i + 1] * 2e3) + ',' + Math.round(v[i + 2] * 2e3);
      if (!seen.has(key)) seen.set(key, groups++);
      group[i / 6] = seen.get(key);
      for (let a = 0; a < 3; a++) { lo[a] = Math.min(lo[a], v[i + a]); hi[a] = Math.max(hi[a], v[i + a]); }
    }
    const size = hi.map((h, a) => h - lo[a]), axes = [0, 1, 2].sort((a, b) => size[b] - size[a]);
    const ink = [3, 4, 5].map(a => Math.round(v[start + a] * 255)).join(',');
    // A round part (an orb, a wide capsule) is anything with eight faces or more that is not a box: cut once, and twice when it is a body.
    const faces = (end - start) / 18, round = faces >= 8 && !(faces === 12 && seen.size === 8);
    const part = { start, end, long: size[axes[0]], thin: size[axes[2]] < .2 * size[axes[0]], axes, cuts: !round ? 0 : size[axes[0]] * big >= .6 ? 2 : 1 };
    part.surface = surfaceOf(wear, part, frame.materials.get(n), ink);
    parts.push(part);
  });
  life = { shape, parts, group, normals: new Float32Array(groups * 3), time: null };
  const triangles = parts.reduce((n, part) => n + (part.end - part.start) / 18 * 4 ** part.cuts, 0);
  life.out = new Float32Array(triangles * 18);
  // Every member of a school wears the same animated mesh at a different pose in the water.
  Object.defineProperty(life.out, 'poseRevision', { writable: true, value: null });
  life.skin = new Float32Array(triangles * SKIN_FLOATS);
  dress(life, v, life.skin);
  setSkin(life.out, life.skin);
  lives.set(kind, life);
  return life;
}
// The mesh of one kind at `time`, and its skin. (All of a kind swim on the one clock, so it is made once a frame.)
export function lifeMesh(kind, time, sample) {
  const life = lifeOf(kind);
  // Only take a pose within half a 60 Hz frame. After a pause, clock
  // correction or late reply use the normal program at the current time.
  const pair = sample?.poses?.[kind];
  const step = pair && Math.round((time - sample.poseTime) * 60);
  const prepared = pair?.[step];
  if (prepared) time = sample.poseTime + step / 60;
  if (life.time !== time) {
    if (prepared) life.out.set(prepared);
    else dress(life, sourceFrame(life.shape, time, true, UNLIT).vertices);
    life.out.poseRevision = life.time = time;
  }
  return { vertices: life.out, skin: life.skin };
}

// The rolling film rarely plays. Save the clock instead of copying a whole
// school every sample. Playback owns its buffer, even on a live wrist screen.
export class RecordedSwimmer {
  constructor(kind, time) {
    this.kind = kind;
    this.time = time;
  }
  mesh() {
    if (!this.vertices) {
      const life = lifeOf(this.kind);
      const out = new Float32Array(life.out.length);
      dress({ ...life, out }, sourceFrame(life.shape, this.time, true, UNLIT).vertices);
      setSkin(out, life.skin);
      this.vertices = out;
    }
    return this.vertices;
  }
}

// What each wave brings: a school of one small fish, and one visit by something larger.
const SCHOOLS = ['goldfish', 'minnow', 'angelfish'];
const GUESTS = [['turtle', 1], ['jellyfish', 4], ['dolphin', 2], ['ray', 1], ['duck', 3]];
const wrap = (n, m) => ((n % m) + m) % m;
export function poolCast(cycle) {
  const school = SCHOOLS[wrap(cycle, SCHOOLS.length)], [guest, count] = GUESTS[wrap(cycle, GUESTS.length)];
  return [...Array.from({ length: school === 'angelfish' ? 5 : 7 }, () => school), ...Array.from({ length: count }, () => guest)];
}

const smooth = t => { const k = Math.max(0, Math.min(1, t)); return k * k * (3 - 2 * k); };
// A fixed scatter for animal `i` of wave `cycle`: the same on every screen.
const scatter = (cycle, i, n) => { const v = Math.sin(cycle * 12.9898 + i * 78.233 + n * 37.719) * 43758.5453; return v - Math.floor(v); };

export const LIFE_IN = FULL_AT - 2.4; // the first animal leaves the lip
const EVERY = .22, HOP = 1.1, SETTLE = 6; // seconds between animals; over the lip; from the splash to its own round
const LAND = 10.2; // metres from the middle: where the court meets the bank
// Every round keeps outside the clock and the thin water of the funnel that opens over it: no nearer the middle than this.
const CLEAR = DRAIN_RADIUS + 1.3, FAR = 8.4;

// Where an animal would be with the bowl full for ever: its own round of the pool.
// `under` is how far its centre rides below the surface, `leap` how far it is thrown above that.
// (`i` is its place in the whole cast, `n` its place among its own kind.)
function track(kind, cycle, i, n, t) {
  const a = k => scatter(cycle, i, k), turn = cycle % 2 ? -1 : 1;
  const hop = (rate, power, k) => Math.max(0, Math.sin(t * rate + 6.2832 * a(k))) ** power;
  if (kind === 'jellyfish') {
    // They hang where the wave left them, and the bell comes up through the surface as it pulses.
    const at = a(0) * 6.2832, r = CLEAR + (FAR - CLEAR) * a(1);
    return { x: Math.sin(at + .03 * t) * r, z: Math.cos(at + .03 * t) * r, under: .3 + .22 * Math.sin(t * 1.1 + 6 * a(2)), still: .25 * turn };
  }
  if (kind === 'duck') {
    const at = a(0) * 6.2832 + turn * .07 * t, r = CLEAR + .4 + (FAR - CLEAR - .4) * a(1);
    return { x: Math.sin(at) * r, z: Math.cos(at) * r, afloat: .05 * Math.sin(t * 1.9 + 6 * a(2)) };
  }
  if (kind === 'turtle') {
    const at = a(0) * 6.2832 + turn * .13 * t, r = FAR - .6 + .8 * Math.sin(t * .21);
    return { x: Math.sin(at) * r, z: Math.cos(at) * r, under: .14 + .08 * Math.sin(t * .8) };
  }
  if (kind === 'ray') {
    // A slow oval round the clock with its wingtips through the surface, and now and then right out of it.
    const p = a(0) * 6.2832 + turn * .2 * t;
    return { x: 8.6 * Math.sin(p), z: (CLEAR + 1.6) * Math.cos(p), under: .12, leap: 2 * hop(.55, 10, 1) };
  }
  if (kind === 'dolphin') {
    // Two abreast round the pool, clear of the water once in each round of the phase.
    const at = a(0) * .5 + n * .34 + turn * .46 * t, r = CLEAR + 1.6 + n * 1.1;
    return { x: Math.sin(at) * r, z: Math.cos(at) * r, under: .5, leap: 3 * Math.max(0, Math.sin(t * 1.05 + n * .8 + 6 * a(1))) ** 2 };
  }
  // The school keeps to one arc of a ring, each fish weaving in its own lane and hopping clear in its own time.
  const lane = CLEAR + .5 + (FAR - CLEAR - 1) * a(1), at = cycle * 2.4 + (a(0) - .5) * .9 + turn * (.3 + .04 * a(2)) * t;
  const r = lane + .5 * Math.sin(t * .7 + 6 * a(3));
  const tall = kind === 'angelfish' ? .2 : 0;
  return { x: Math.sin(at) * r, z: Math.cos(at) * r, under: .14 + tall + .1 * a(4) + .07 * Math.sin(t * .9 + 6 * a(5)), leap: (kind === 'minnow' ? .8 : 1.1) * hop(kind === 'minnow' ? 2.1 : 1.5, 8, 6) };
}

// One animal's centre at wave age `age`, or null when it is not in the pool.
function centre(kind, wash, i, n, age) {
  const { cycle, angle } = wash, begin = LIFE_IN + EVERY * i, end = DRAIN_AT + 5 + 5 * scatter(cycle, i, 9);
  if (age < begin || age >= end) return null;
  let { x, z, under, leap = 0, afloat, still } = track(kind, cycle, i, n, age);
  let size = 1;
  // Round and down the drain: the ring closes as the vortex turns it, and the funnel takes it.
  if (age > DRAIN_AT) {
    const k = smooth((age - DRAIN_AT - .4) / (end - DRAIN_AT - .4)), spin = 7 * k * k;
    const r = Math.hypot(x, z) * (1 - k), at = Math.atan2(x, z) + spin;
    x = Math.sin(at) * r; z = Math.cos(at) * r;
    size = Math.min(1, r / 1.6 + .08);
    leap *= 1 - k;
  }
  // It comes in over the lip at the wave's bearing, and from the splash swims out to its round.
  const from = angle + (scatter(cycle, i, 7) - .5) * 1.1, sin = Math.sin(from), cos = Math.cos(from);
  const out = smooth((age - begin - HOP) / SETTLE);
  x = sin * LAND + (x - sin * LAND) * out; z = cos * LAND + (z - cos * LAND) * out;
  leap *= out;
  const floor = bowlHeight(x, z, WALK.inner), top = bowlSurface({age, slope:wash.slope}, x, z);
  let y;
  if (Number.isFinite(top) && top - floor > .12) {
    const room = top - floor;
    y = afloat != null ? top + afloat - .1 : Math.max(floor + .1, top - under) + leap;
    // The funnel thins to a film at the grate: an animal going down it grows small with the water over it.
    if (age > DRAIN_AT) size = Math.min(size, (room - .1) / .8);
  } else if (age > DRAIN_AT) return null; // (the water has left it)
  else y = floor + .15;
  const k = (age - begin) / HOP;
  if (k < 1) {
    const sx = sin * (WALK.inner - .2), sz = cos * (WALK.inner - .2), sy = WALK.y + .5;
    x = sx + (x - sx) * k; z = sz + (z - sz) * k;
    y = sy + (y - sy) * k * k + 1.1 * 4 * k * (1 - k);
    size = Math.min(1, .4 + k * 1.5);
  }
  return { x, y, z, size, still };
}

// Everything in the pool now: [{ i, kind, shape, mid, x, y, z, yaw, pitch, scale }], `i` its place in the cast, `y` the body's centre.
// Heading comes from where it will be a moment on, so a leap noses over and a turn is followed.
export function poolLife(wash) {
  if (!wash || !(wash.age >= LIFE_IN) || wash.age >= WASH_END) return [];
  const out = [], cast = poolCast(wash.cycle), dt = .06;
  for (let i = 0; i < cast.length; i++) {
    const kind = cast[i], n = i - cast.indexOf(kind), now = centre(kind, wash, i, n, wash.age);
    if (!now) continue;
    const next = centre(kind, wash, i, n, wash.age + dt) || now;
    const dx = next.x - now.x, dy = next.y - now.y, dz = next.z - now.z, run = Math.hypot(dx, dz);
    const yaw = now.still != null ? now.still * wash.age + i * 1.7 : Math.atan2(dx, dz);
    const flat = kind === 'duck' || now.still != null;
    const pitch = flat ? 0 : -Math.max(-1.2, Math.min(1.2, Math.atan2(dy, Math.max(run, .02))));
    out.push({ i, kind, shape: poolShape(kind), mid: POOL_LIFE[kind].mid, x: now.x, y: now.y, z: now.z, yaw, pitch, scale: now.size * POOL_LIFE[kind].big });
  }
  return out;
}

// The smaller school stays in the hull between waves. The turtle cuts
// across the circle of light while the fish swim around its edge.
export function skylightLife(time) {
  const out=[];
  function swim(kind,a,r,y,scale,sign) {
    const x=r*Math.sin(a), z=r*Math.cos(a);
    out.push({kind,shape:poolShape(kind),mid:POOL_LIFE[kind].mid,x,y,z,
      yaw:a+sign*Math.PI/2,pitch:0,scale});
  }
  swim('turtle',time*.34,2,-2.5+.36*Math.sin(.7*time),1.25,1);
  for (let i=0;i<6;i++) {
    const a=-time*.53+i*.21;
    swim('goldfish',a,3.65+.6*Math.sin(i*8+a),-1.85+.45*Math.cos(i*4+2*a),.73+.06*i,-1);
  }
  for (let i=0;i<3;i++) {
    const a=time*.13+i*2.1;
    swim('jellyfish',a,5.7,-2.25+.56*Math.sin(a*5),.86,1);
  }
  return out;
}

// The pose to hand `draw` (view.mjs): a shape turns about its own ground, so step back from the centre by `mid`.
export function lifePose({ x, y, z, yaw, pitch, scale, mid }) {
  const h = mid * scale, sp = Math.sin(pitch);
  return [x - h * Math.sin(yaw) * sp, y - h * Math.cos(pitch), z - h * Math.cos(yaw) * sp, yaw, pitch, scale];
}
