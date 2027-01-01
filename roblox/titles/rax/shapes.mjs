// The raxbowl's shapes for the room, out of rax's own modules, so that a shape changed in rax is changed here by
// running this again:  node roblox/titles/rax/shapes.mjs
//
//   rax/skate-bowl.mjs   BOWL_SIDES, BOWL_COURT, BOWL_LIP, bowlRings, bowlHeight: the court, the bank's rings, the lip
//   rax/trampoline.mjs   TOWER_TRAMPOLINE.half, the roof's radius; BOWL_TRAMPOLINE, the mat and the ring round it
//   rax/bowl-walk.mjs    WALK; drawWalk, run here with a `quad` and a `tri` that write down what they are given:
//                        the deck, its underside, its outer face and brackets, and the glass rail's edges and feet
//   rax/bowl-ship.mjs    paintShip, run the same way: the tub's bands from the walk's edge down to the keel;
//                        shipBoxes, the posts a swimmer meets on the tub's circle at the waterline
//   rax/flagstones.mjs   flagstones and holed, run for a count of rax's own stones and triangles (`--stones` prints
//                        every corner, for checking shared/Stones.luau against it)
//   rax/paint.mjs        tint, the shade of a face turned from the light
//
// Written as src/shared/Shapes.luau, which server/Bowl.luau, shared/Stones.luau and client/Surface.luau read.
// Lengths are rax's metres and places are rax's own (its z is Roblox's -z).
import { writeFileSync } from 'node:fs';
import { BOWL_SIDES, BOWL_COURT, BOWL_LIP, bowlRings, bowlHeight } from '../../../rax/skate-bowl.mjs';
import { TOWER_TRAMPOLINE, BOWL_TRAMPOLINE } from '../../../rax/trampoline.mjs';
import { BOWL_MAT_SIDES } from '../../../rax/trampoline-props.mjs';
import { WALK, drawWalk } from '../../../rax/bowl-walk.mjs';
import { paintShip, shipBoxes } from '../../../rax/bowl-ship.mjs';
import { flagstones, holed } from '../../../rax/flagstones.mjs';
import { tint } from '../../../rax/paint.mjs';

const half = TOWER_TRAMPOLINE.half;
const n = v => String(Math.round(v * 1e5) / 1e5), mm = v => String(Math.round(v * 1e4) / 1e4);
const list = values => `{ ${values.join(', ')} }`;
const hex = c => `0x${c.toString(16).padStart(6, '0')}`;

// The bank's rings, court to lip: { radius, height … }. (bowlRings starts with the middle and ends with the roof's edge.)
const rings = bowlRings(half).slice(1, -1);
// The bank's arc is not exported. The ring half way up it is at sin(A/2)/sin(A) of the bank's width, which is 1/(2 cos(A/2)).
const ratio = (rings[4] - BOWL_COURT) / (BOWL_LIP - BOWL_COURT), angle = 2 * Math.acos(1 / (2 * ratio));

// A model's faces as they are drawn: points told apart to a tenth of a millimetre, inks, and faces of four
// points and four inks (a triangle's fourth point is 0).
function sheet() {
  const points = [], at = new Map(), inks = [], inkAt = new Map(), faces = [];
  const point = p => {
    const key = p.map(mm).join(',');
    if (!at.has(key)) { at.set(key, points.length / 3 + 1); points.push(...p.map(mm)); }
    return at.get(key);
  };
  const ink = c => {
    if (!inkAt.has(c)) { inkAt.set(c, inks.length + 1); inks.push(hex(c)); }
    return inkAt.get(c);
  };
  const face = (corners, colors) => {
    const c = Array.isArray(colors) ? colors : corners.map(() => colors);
    faces.push(...corners.map(point), ...(corners.length === 3 ? [0] : []), ...c.map(ink), ...(corners.length === 3 ? [ink(c[2])] : []));
  };
  return {
    quad: (a, b, c, d, colors) => face([a, b, c, d], colors),
    tri: (a, b, c, colors) => face([a, b, c], colors),
    text: () => `{ points = ${list(points)}, inks = ${list(inks)}, faces = ${list(faces)} }`,
    count: () => faces.length / 8,
  };
}

// The walk and the glass rail's edges come from one call: the deck's faces first, three to a side and a bracket
// to every fourth, then nine to a pane (bowl-walk.mjs drawWalk, drawPanelEdges).
const deck = sheet(), glass = sheet(), panes = [];
let drawn = 0, pane = [];
const deckFaces = BOWL_SIDES * 3;
drawWalk({
  quad(a, b, c, d, colors) {
    if (drawn++ < deckFaces) return deck.quad(a, b, c, d, colors);
    glass.quad(a, b, c, d, colors);
    // (A pane's first face is its top and its third its foot: the glass itself is the box between them.)
    pane.push([a, b, c, d]);
    if (pane.length === 9) {
      const [top, , low] = pane, mid = k => (top[0][k] + top[1][k] + top[2][k] + top[3][k]) / 4;
      panes.push([mid(0), mid(2), Math.hypot(top[1][0] - top[0][0], top[1][2] - top[0][2]), Math.hypot(top[3][0] - top[0][0], top[3][2] - top[0][2]), low[0][1], top[0][1]].map(n));
      pane = [];
    }
  },
  tri: (a, b, c, colors) => deck.tri(a, b, c, colors),
}, { stone: null, deck: null, tint });

const tub = sheet();
paintShip({ box() {}, quad: tub.quad });
// The posts a swimmer meets (bowl-ship.mjs:664): every other box is the post itself, the rest its thin top.
const posts = shipBoxes.filter(b => !b.platform), post = posts[0];
const hull = { posts: posts.length, radius: Math.hypot((post.xMin + post.xMax) / 2, (post.zMin + post.zMax) / 2), side: post.xMax - post.xMin, low: post.yMin, high: post.yMax };

// rax's own stones, counted: the room's are made again in Luau (shared/Stones.luau), and must come to the same.
const heightAt = (x, z) => bowlHeight(x, z, half);
let cells = 0;
const stones = flagstones(half, heightAt, { court: BOWL_COURT, bowlPaint: true, song: { capture() { cells++; } } });
const hole = BOWL_TRAMPOLINE.half + BOWL_TRAMPOLINE.ring;
const court = holed(stones, BOWL_TRAMPOLINE.x, BOWL_TRAMPOLINE.z, hole, BOWL_MAT_SIDES);
if (process.argv.includes('--stones')) {
  // x y z ink for each corner, three lines to a triangle, before the mat's hole is cut.
  const lines = [];
  for (const [a, b, c, colors] of stones) for (const [i, p] of [a, b, c].entries()) lines.push([...p.map(v => v.toFixed(4)), colors[i]].join(' '));
  writeFileSync(1, lines.join('\n') + '\n');
  process.exit(0);
}

writeFileSync(new URL('./src/shared/Shapes.luau', import.meta.url), `-- Made by shapes.mjs from rax/skate-bowl.mjs, bowl-walk.mjs, bowl-ship.mjs, trampoline.mjs and flagstones.mjs. Do not edit.
-- Run it again when rax's bowl changes:  node roblox/titles/rax/shapes.mjs
-- The raxbowl: rax's metres, rax's places (its z is Roblox's -z), the court's top at 0.
--   bowl     sides round, the roof's radius, the court's and the lip's, the lip's height, the bank's arc in
--            radians, and the bank's rings from the court to the lip: { radius, height … }
--   mat      the court's mat: its radius, the ring round it, the hole in the stones, and that hole's sides
--   walk     the deck round the lip: where it starts and ends, its top, its thickness, the rail's height and circle
--   deck     the deck as rax draws it: top, underside, outer face and brackets
--   glass    the rail's polished edges and feet, and \`panes\`, the glass between them: { x, z, wide, thick, low, high … }
--   tub      the bowl's outside from the deck's edge down to the keel, in bands
--   hull     what a swimmer meets of it: square posts shoulder to shoulder on a circle, their side and their heights
--   stones   how many stones rax lays and how many triangles it draws them in, before and after the mat's hole
-- A sheet (deck, glass, tub) is { points = { x, y, z … }, inks = { colour … }, faces = { four points, four inks … } },
-- counted from 1; a face whose fourth point is 0 is a triangle.
return {
	bowl = { sides = ${BOWL_SIDES}, half = ${n(half)}, court = ${n(BOWL_COURT)}, lip = ${n(BOWL_LIP)}, high = ${n(bowlHeight(half, 0, half))}, angle = ${String(Math.round(angle * 1e9) / 1e9)},
		rings = ${list(rings.flatMap(r => [String(r), String(bowlHeight(r, 0, half))]))} },
	mat = { half = ${n(BOWL_TRAMPOLINE.half)}, ring = ${n(BOWL_TRAMPOLINE.ring)}, hole = ${n(hole)}, sides = ${BOWL_MAT_SIDES} },
	walk = { inner = ${n(WALK.inner)}, outer = ${n(WALK.outer)}, y = ${n(WALK.y)}, thick = ${n(WALK.thick)}, rail = ${n(WALK.rail)}, railAt = ${n(WALK.railAt)} },
	hull = { posts = ${hull.posts}, radius = ${n(hull.radius)}, side = ${n(hull.side)}, low = ${n(hull.low)}, high = ${n(hull.high)} },
	stones = { count = ${cells}, triangles = ${stones.length}, holed = ${court.length} },
	panes = ${list(panes.flat())},
	deck = ${deck.text()},
	glass = ${glass.text()},
	tub = ${tub.text()},
}
`);
console.log(JSON.stringify({ deck: deck.count(), glass: glass.count(), panes: panes.length, tub: tub.count(), stones: cells, triangles: stones.length }));
