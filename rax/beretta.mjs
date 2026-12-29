// 🔫 The Beretta (2026-12-27, @jeffrey: "only 6 bullet clip / new type of
// pistol with smoke coming out lets call it a beretta ... super reeeealistic
// / and shiny like a cs 1.6 deagle"). It lies in the middle of the ice while
// the bowl is ice, and whoever walks up to it takes it. (Until 2026-12-29 it
// lay on the plate at the top of the maypole, which the ice no longer has.)
// Six rounds, then it is loaded again by itself.
//
// Its rounds are the only ones here with a weight: more than twice as fast as
// any other gun's, spent in what they meet squarely, and thrown off a hard
// surface at a low angle slower than they came (`glances`).
//
// The gun is three KidLisp objects drawn at one place, as Raxbear is: the
// frame, which is also the thing the room knows (its barrel does not move, so
// the muzzle is found in it), the slide, and the grip with its magazine. All
// three are posed by one number, `time` (berettaPose):
//   0 at rest · 0..1 a shot, the slide back and home · 2..3 loading again
export const BERETTA = Object.freeze({
  id: 'house-beretta', name: 'Beretta', shots: 6, interval: .19, reload: 1.7, cycle: 120, // (cycle: ms the slide takes)
  speed: 75, glance: .42, keep: .55, bounces: 2, // (m/s; the most squarely it may meet a thing and still go on, what it keeps, how often)
  push: 5.5, lift: 1.8, // (a body it meets on the ice is shoved)
  body: 34, head: 100, // (of 100 health: three to the body, one to the head)
  shelf: .03, back: 6, // (where it lies, m; s until a shot Raxbear is found again)
});
export const berettaId = id => id === BERETTA.id;

// Whether a round goes on from a surface it met along `dir`, and how fast. Null: it is spent there.
export function glances(b, dir, normal) {
  const square = -(dir.x * normal.x + dir.y * normal.y + dir.z * normal.z);
  return square > BERETTA.glance || b.bounces >= BERETTA.bounces ? null : BERETTA.keep;
}

// What the three are posed by, from ms since its last shot and how much of the loading is done (0..1, or null).
export const berettaPose = (since, loading) => loading != null ? 2 + Math.max(0, Math.min(1, loading))
  : since >= 0 && since < BERETTA.cycle ? since / BERETTA.cycle : 0;

const W = .042, STEEL = '(material steel) (ink 158 164 176)', DARK = '(material steel) (ink 88 92 102)', BLACK = '(material plain) (ink 14 15 18)';
const LETS = `(let shot (max 0 (min 1 time)))
(let load (max 0 (min 1 (- time 2))))
(let empty (max 0 (min 1 (* 20 (- time 1.9)))))
(let shut (max 0 (min 1 (* 16 (- load .84)))))
(let kick (max 0 (sin (* pi shot))))
(let back (* -.088 (max kick (* empty (- 1 shut)))))
(let out (* (max 0 (min 1 (* 5 (- load .06)))) (- 1 (max 0 (min 1 (* 4.5 (- load .5)))))))`;
const n = v => +v.toFixed(4);
const quad = (...p) => `(quad ${p.flat().map(n).join(' ')})`;
const slab = (...p) => `(slab ${p.map(n).join(' ')})`;
const rod = (...p) => `(capsule ${p.map(n).join(' ')})`;
// Both sides of a thing at once: `f(1)` and `f(-1)`.
const sides = f => [f(1), f(-1)].join('\n');
// A four-cornered face across x = ±: from (y, z, half-width) to the next.
const across = (a, b) => quad([-a[2], a[0], a[1]], [a[2], a[0], a[1]], [b[2], b[0], b[1]], [-b[2], b[0], b[1]]);

// The grip slab comes first: a hand is set to the first part (armory.mjs pistolGrip).
export const BERETTA_FRAME = `; Beretta
${LETS}
(ink 24 25 29)
(move 0 .15 -.018 (rotate x .2 (slab -.031 -.134 -.05 .031 .13 .05)))
${DARK}
(move 0 .15 -.018 (rotate x .2 (slab -.02 -.136 -.062 .02 .135 .062)))
(slab -.036 .274 -.098 .036 .318 .1)
(slab -.033 .28 .1 .033 .318 .315)
${across([.28, .315, .033], [.262, .29, .022])}
${across([.262, .29, .022], [.262, .13, .022])}
${sides(s => quad([s * .033, .28, .1], [s * .033, .28, .315], [s * .022, .262, .29], [s * .022, .262, .11]))}
(capsule 0 .272 .205 0 .2 .222 .02 6)
(capsule 0 .2 .222 0 .165 .19 .02 6)
(capsule 0 .165 .19 0 .163 .085 .02 6)
${STEEL}
(capsule 0 .362 .02 0 .362 .418 .037 8)
(capsule 0 .326 .1 0 .326 .37 .02 6)
${BLACK}
(capsule 0 .362 .42 0 .362 .4335 .02 8)
${STEEL}
(move 0 .272 .128 (rotate x (* .42 kick)
  (capsule 0 0 0 0 -.045 .012 .013 6)
  (capsule 0 -.045 .012 0 -.082 -.002 .012 6)))
(move 0 .318 -.092 (rotate x (- 0 (* .75 (max kick (* empty (- 1 shut)))))
  (capsule 0 0 0 0 .05 -.024 .014 6)
  (orb 0 .06 -.03 .018 6)))
(capsule -.047 .345 -.066 .047 .345 -.066 .021 6)
(slab -.04 .296 .03 .04 .306 .098)
(orb -.034 .296 .175 .012 6)
(move 0 0 back
${DARK}
  (slab -.026 .404 -.09 -.008 .42 -.068)
  (slab .008 .404 -.09 .026 .42 -.068)
  (slab -.006 .404 .37 .006 .419 .39)
  (material emissive) (ink 255 250 235)
  (slab -.0035 .4095 .363 .0035 .4165 .3695))`;

// Its slide: a solid back with cocking cuts, open along the top so that the barrel shows, and the bridge at the muzzle.
const open = [.1, .31], lo = .32, hi = .404, bevel = .015;
const wall = (z0, z1, top) => sides(s => quad([s * W, lo, z0], [s * W, lo, z1], [s * W, top - bevel, z1], [s * W, top - bevel, z0]))
  + '\n' + sides(s => quad([s * W, top - bevel, z0], [s * W, top - bevel, z1], [s * (W - bevel), top, z1], [s * (W - bevel), top, z0]));
export const BERETTA_SLIDE = `; Beretta slide
${LETS}
(move 0 0 back
${STEEL}
${wall(-.098, open[0], hi)}
${across([hi, -.098, W - bevel], [hi, open[0], W - bevel])}
${across([lo, -.098, W], [hi - bevel, -.098, W])}
${across([hi - bevel, -.098, W], [hi, -.098, W - bevel])}
${across([hi, open[0], W - bevel], [.345, open[0] + .006, W - .012])}
${wall(open[0], open[1], .378)}
${sides(s => quad([s * (W - bevel), .378, open[0]], [s * (W - bevel), .378, open[1]], [s * .021, .345, open[1]], [s * .021, .345, open[0]]))}
${wall(open[1], .392, hi - .004)}
${across([hi - .004, open[1], W - bevel], [hi - .004, .392, W - bevel])}
${across([.378, open[1], W - bevel], [hi - .004, open[1], W - bevel])}
${across([hi - .004, .392, W - bevel], [.383, .4, W - .01])}
${sides(s => quad([s * W, lo, .392], [s * W, .385, .392], [s * .02, .383, .4], [s * .02, lo, .4]))}
(ink 34 36 42)
(slab -.0426 .33 -.0865 .0426 .386 -.081)
(slab -.0426 .33 -.0725 .0426 .386 -.067)
(slab -.0426 .33 -.0585 .0426 .386 -.053)
(slab -.0426 .33 -.0445 .0426 .386 -.039)
(slab .036 .366 .052 .0432 .374 .098))`;

// Its grip panels, and the magazine, which drops out of it and goes home again. Written a way up, and drawn as far down:
// a thing may not be carried under its own ground.
export const BERETTA_LIFT = 1;
export const BERETTA_GRIP = `; Beretta grip
${LETS}
(move 0 ${.15 + BERETTA_LIFT} -.018 (rotate x .2
  (material gloss)
  (ink 30 27 28)
  ${sides(s => rod(s * .0265, -.095, -.012, s * .0265, .085, -.012, .058, 6))}
  ${sides(s => rod(s * .0265, -.095, .014, s * .0265, .085, .014, .05, 6))}
  (ink 12 12 14)
  (repeat 5 i (slab -.0565 (+ -.088 (* i .036)) -.03 .0565 (+ -.081 (* i .036)) .03))
  (material iridescent) (ink 224 184 92)
  ${sides(s => slab(Math.min(s * .051, s * .0575), .012, -.009, Math.max(s * .051, s * .0575), .03, .009))}
  (move 0 (* -.62 out) 0
    ${STEEL}
    (slab -.017 -.135 -.04 .017 .12 .038)
    ${DARK}
    (slab -.027 -.156 -.054 .027 -.138 .058)
    (material gloss) (ink 226 170 72)
    (capsule 0 .125 -.026 0 .125 .012 .021 6)
    (ink 196 104 62)
    (capsule 0 .127 .014 0 .127 .03 .016 6))))`;
