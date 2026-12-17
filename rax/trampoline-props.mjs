import { model, smallWidth, tint } from './paint.mjs';
import {
  TRAMPOLINE,
  TOWER_TRAMPOLINE,
  BOWL_TRAMPOLINE,
  TRAMPOLINE_TIMING,
  TRAMPOLINE_STEPS,
  TRAMPOLINE_POSTS,
  trampolineHeight,
} from './trampoline.mjs';
import { glyphs, ascent } from './chunky-font.mjs';

const { x, z, half, height, size } = TRAMPOLINE;
const rim = half + 0.22;
const steel = 0x80969f,
  foot = 0x364952,
  vinyl = 0xcd593d;

// The shadow system projects this footprint from the sprung surface to the actual roof.
export const trampolineShadow = model(({ box }) => box(0, height - 0.05, 0, 2 * half, 0.1, 2 * half, 0));
const chassis = model(({ box, quad }) => {
  for (const sign of [-1, 1]) {
    // Galvanized rails with short protective pads and openings at each spring.
    box(0, height - 0.12, sign * rim, 2 * rim + 0.11, 0.12, 0.11, steel, foot);
    box(sign * rim, height - 0.12, 0, 0.11, 0.12, 2 * rim - 0.1, steel, foot);
    for (let i = -2; i <= 2; i++) {
      const at = i * rim * 0.4;
      box(at, height + 0.004, sign * rim, rim * 0.36, 0.12, 0.16, vinyl, 0x933a30, 0xeb7850);
      box(sign * rim, height + 0.004, at, 0.16, 0.12, rim * 0.36, vinyl, 0x933a30, 0xeb7850);
    }
  }
  // Steps and legs use their collision faces; the space underneath stays open.
  for (const b of [...TRAMPOLINE_POSTS, ...TRAMPOLINE_STEPS]) {
    const w = b.xMax - b.xMin,
      h = b.yMax - b.yMin,
      d = b.zMax - b.zMin;
    const cx = (b.xMin + b.xMax) / 2 - x,
      cz = (b.zMin + b.zMax) / 2 - z;
    const step = b.fixture === 'trampolineStep';
    box(cx, (b.yMin + b.yMax) / 2, cz, w, h, d, step ? 0x667d87 : steel, foot, step ? 0x9eafae : steel);
    if (step) box(cx - w / 2 + 0.025, b.yMax + 0.003, cz, 0.043, 0.006, d - 0.03, 0xe89c63);
  }
  // The open stair treads sit on two inclined steel stringers.
  const low = TRAMPOLINE_STEPS[0],
    high = TRAMPOLINE_STEPS.at(-1);
  for (const side of [-1, 1]) {
    const cz = side * 0.4,
      cuts = [
        [low.xMin - x, 0.02],
        [high.xMax - x, high.yMin - 0.022],
      ];
    const [a, b] = cuts.map(([cx, cy]) => [
      [cx, cy, cz - 0.025],
      [cx, cy, cz + 0.025],
      [cx, cy + 0.055, cz + 0.025],
      [cx, cy + 0.055, cz - 0.025],
    ]);
    for (let i = 0; i < 4; i++) quad(a[i], a[(i + 1) % 4], b[(i + 1) % 4], b[i], i === 2 ? steel : foot);
  }
  // A rectangular steel ribbon viewed from above: the spring ends hook over the rim.
  for (let side = 0; side < 4; side++)
    for (let k = 0; k < 10; k++) {
      const t = ((k + 0.5) / 10) * 2 * half - half;
      const point = (u, v) => {
        const a = t + u,
          b = half + v;
        return side === 0
          ? [a, height - 0.025, b]
          : side === 1
            ? [-b, height - 0.025, a]
            : side === 2
              ? [-a, height - 0.025, -b]
              : [b, height - 0.025, -a];
      };
      let old = 0;
      for (let j = 0; j < 7; j++) {
        const next = j === 6 ? 0 : j % 2 ? 0.03 : -0.03,
          from = 0.006 + j * 0.03,
          to = from + 0.03;
        quad(
          point(old - 0.012, from),
          point(old + 0.012, from),
          point(next + 0.012, to),
          point(next - 0.012, to),
          j % 2 ? 0x798b93 : 0xcbdde0
        );
        old = next;
      }
    }
});

// Subdivide on cloth-cell boundaries. Woven bands and the centre stitch follow the
// same bilinear height field as the feet, including an off-centre travelling wave.
const divisions = (size - 1) * 2,
  stride = (2 * half) / divisions;
const colours = [0x314854, 0x374c55],
  edge = 0x65818b,
  thread = 0xe7c3a0;
let prior = '',
  mesh;
export function trampolineMat(state) {
  const packed = state.heights ? state.snapshot() : state;
  const key = packed.filter((_, i) => !(i % 2)).join(',');
  if (mesh && key === prior) return mesh;
  const nodes = Array.from({ length: divisions + 1 }, (_, j) =>
    Array.from({ length: divisions + 1 }, (_, i) => {
      const dx = i * stride - half,
        dz = j * stride - half;
      return [dx, trampolineHeight(state, x + dx, z + dz), dz];
    })
  );
  mesh = model(({ quad }) => {
    for (let j = 0; j < divisions; j++)
      for (let i = 0; i < divisions; i++) {
        const a = nodes[j][i],
          b = nodes[j][i + 1],
          c = nodes[j + 1][i + 1],
          d = nodes[j + 1][i];
        const light = Math.max(
          0.61,
          Math.min(1.28, 1 + (0.65 * (b[1] - a[1]) - 0.44 * (d[1] - a[1])) / stride)
        );
        const border = i === 0 || j === 0 || i === divisions - 1 || j === divisions - 1;
        quad(a, b, c, d, tint(border ? edge : colours[(i + j) % 2], light));
      }
    // A narrow stitched cross is easy to follow when the central grid is deflected.
    for (const alongX of [true, false])
      for (let i = -2; i < 2; i++) {
        const point = (a, b) => {
          const sx = alongX ? a : b,
            sz = alongX ? b : a;
          return [sx, trampolineHeight(state, x + sx, z + sz) + 0.008, sz];
        };
        const a = i * stride + 0.019,
          b = (i + 1) * stride - 0.019,
          w = 0.029;
        quad(point(a, -w), point(b, -w), point(b, w), point(a, w), thread);
      }
  });
  prior = key;
  return mesh;
}
// Each ring samples the shared cloth in world coordinates. The rim is pinned;
// the narrow woven bands and centre stitch make the displacement legible.
let towerMesh, towerKey;
export function towerTrampolineMat(state = []) {
  const {half:radius, height:rimY} = TOWER_TRAMPOLINE;
  const packed = state.heights ? state.snapshot() : state;
  // 🏷️ (The key is the cloth's shape to the nearest 2 mm: a mat at rest is the same mesh frame after frame, so it is kept on the card (resident.mjs) instead of made again for a sub-millimetre stir.)
  const key = packed.filter((_,i) => !(i % 2)).map((h) => Math.round(h * 500)).join(',');
  if (towerMesh && key === towerKey) return towerMesh;
  const sectors = 48, rings = 9, nodes = [];
  for (let ring = 0; ring <= rings; ring++) {
    const band = [], r = ring * (radius-.12) / rings;
    for (let i=0; i<sectors; i++) {
      const a = 2*Math.PI*i/sectors, x = r*Math.sin(a), z = r*Math.cos(a);
      band.push([x, trampolineHeight(state,x,z,TOWER_TRAMPOLINE), z]);
    }
    nodes.push(band);
  }
  towerMesh = model(({tri,quad}) => {
    for (let i=0; i<sectors; i++) {
      const j = (i+1)%sectors;
      for (let n=1; n<=rings; n++) {
        const a=nodes[n-1][i], b=nodes[n][i], c=nodes[n][j], d=nodes[n-1][j];
        const shade = Math.max(.65, Math.min(1.3, 1 + .45*(b[1]-a[1])));
        const color = tint(n === 1 ? 0x7dbdb3 : (n+i)%2 ? 0x344953 : 0x40575e, shade);
        if (n === 1) tri(a,b,c,color);
        else quad(a,b,c,d,color);
      }
      const lip = (k,y) => [Math.sin(2*Math.PI*k/sectors)*radius,y,Math.cos(2*Math.PI*k/sectors)*radius];
      const a=lip(i,rimY), b=lip(j,rimY);
      quad(nodes[rings][i],a,b,nodes[rings][j], i%4 ? 0xd58759 : 0xffbd77);
      quad(a,lip(i,rimY-.18),lip(j,rimY-.18),b,0x8d5345);
    }
    for (const across of [false,true]) {
      const stitch=(l,w) => {
        const x=across?l:w, z=across?w:l;
        return [x,trampolineHeight(state,x,z,TOWER_TRAMPOLINE)+.018,z];
      };
      for(let k=-4;k<4;k++) {
        const a=k*.21+.018, b=(k+1)*.21-.018;
        quad(stitch(a,-.036),stitch(a,.036),stitch(b,.036),stitch(b,-.036),thread);
      }
    }
  });
  towerKey=key;
  return towerMesh;
}
// 🔤 The bowl mat's name, stamped on its cloth (2026-12-07, @jeffrey: "can
// the origin tramp be on the tramp itself … the texture … an dso it bounces
// iwrht the bounce"; it lies at 0,0,0, the world's origin). Twice round a
// band of the cloth in the chunky face's pixels, the tops of the letters in
// toward the middle, so it reads the right way up from anywhere round the
// mat, and the first "origin" faces the south. Each pixel is a quad whose
// corners are put on the cloth where they are (bowlTrampolineMat), a hair
// over it, so the words go down and up with it.
const MAT_NAME = 'origin tramp + ', MAT_LIFT = 0.012;
const MAT_LETTERS = (() => {
  const g = BOWL_TRAMPOLINE, turn = Math.PI * 2, text = MAT_NAME.repeat(2), face = (ch) => glyphs[ch] || glyphs['?'];
  const wide = [...text].reduce((w, ch) => w + face(ch)[4], 0), da = turn / wide;
  const outer = (g.half - .09) * .9, s = (outer - ascent * .07 / 2) * da, inner = outer - ascent * s; // (a pixel as tall as it is wide, halfway up the letters)
  const name = [...'origin tramp'].reduce((w, ch) => w + face(ch)[4], 0);
  const list = [];
  let at = Math.PI - (name / 2) * da;
  for (const ch of text) {
    const [w, h, xoff, yoff, advance, rows] = face(ch), ink = ch === '+' ? 0xff5fb4 : 0xf4ead2;
    for (let r = 0; r < h; r++)
      for (let c = 0; c < w; c++) {
        if (!(rows[r] & (128 >> c))) continue;
        const a0 = at + (xoff + c) * da, r0 = inner + (ascent - yoff - h + r) * s;
        list.push([a0, a0 + da, r0, r0 + s, ink]);
      }
    at += advance * da;
  }
  return list;
})();
// 🤸 The bowl's sunk mat (trampoline.mjs BOWL_TRAMPOLINE): the cloth, the dark of its springs over the pit, and a thin pad round it level with the court's stone (view.mjs leaves the floor open there: flagstones.mjs holed). Nothing stands over the floor, so a wheel is drawn rolling straight across.
let bowlMesh, bowlKey;
export function bowlTrampolineMat(state = []) {
  const g = BOWL_TRAMPOLINE, cloth = g.half - .09, pad = g.half + g.ring;
  const packed = state.heights ? state.snapshot() : state;
  const key = packed.filter((_,i) => !(i % 2)).map((h) => Math.round(h * 500)).join(',');
  if (bowlMesh && key === bowlKey) return bowlMesh;
  const sectors = 40, rings = 6;
  const at = (i,r,y) => { const a = 2*Math.PI*i/sectors, x = g.x + r*Math.sin(a), z = g.z + r*Math.cos(a); return [x, y ?? trampolineHeight(state,x,z,g), z]; };
  const nodes = Array.from({length:rings+1}, (_,ring) => Array.from({length:sectors}, (_,i) => at(i, ring*cloth/rings)));
  bowlMesh = model(({tri,quad}) => {
    for (let i=0; i<sectors; i++) {
      const j = (i+1)%sectors;
      for (let n=1; n<=rings; n++) {
        const a=nodes[n-1][i], b=nodes[n][i], c=nodes[n][j], d=nodes[n-1][j];
        const color = tint(n === 1 ? 0x7dbdb3 : (n+(i>>1))%2 ? 0x2c3f49 : 0x384f58, Math.max(.65, Math.min(1.3, 1 + .9*(b[1]-a[1]))));
        if (n === 1) tri(a,b,c,color);
        else quad(a,b,c,d,color);
      }
      const rim = [at(i,g.half,0), at(j,g.half,0)], edge = [at(i,pad,0), at(j,pad,0)];
      quad(nodes[rings][i],rim[0],rim[1],nodes[rings][j], i%2 ? 0x0b0e11 : 0x59676d);
      // Recessed drain slots sit outside the springs. The rails stay
      // level with the approach so a skateboard rolls over the rim.
      const inner = g.half+.018, outer = pad-.022;
      quad(rim[0],edge[0],edge[1],rim[1],0x081620);
      for (const [r,s,ink] of [[g.half,inner,0x86a1a7],[outer,pad,0xb4c7bd]])
        quad(at(i,r,.003),at(i,s,.003),at(j,s,.003),at(j,r,.003),ink);
      for (const k of [i,i+.5])
        quad(at(k,inner,.004),at(k+.1,outer,.004),at(k+.23,outer,.004),at(k+.13,inner,.004),
          i%5 ? 0x7d959c : 0xffbb66);
    }
    const on = (a, r) => { const x = g.x + r*Math.sin(a), z = g.z + r*Math.cos(a); return [x, trampolineHeight(state,x,z,g) + MAT_LIFT, z]; };
    for (const [a0, a1, r0, r1, ink] of MAT_LETTERS) quad(on(a0,r0), on(a0,r1), on(a1,r1), on(a1,r0), ink); // 🔤
  });
  bowlKey = key;
  return bowlMesh;
}
export function drawTrampoline(draw, state) {
  draw(chassis, x, 0, z);
  draw(trampolineMat(state), x, 0, z, 0, 0, 1, 0, false);
}

// The bead uses fractional room time. Its bed follows the local player's cloth contact.
export function bounceCue(p, input, matPhase, geometry = TRAMPOLINE) {
  const beat = p?.trampolineBeat;
  const near =
    p?.alive &&
    !p.bike &&
    !p.balloon &&
    (geometry.round ? Math.hypot(p.x-geometry.x, p.z-geometry.z) : Math.max(Math.abs(p.x-geometry.x),Math.abs(p.z-geometry.z))) < geometry.half + .35 &&
    p.y >= geometry.height + 1 && p.y < geometry.height + 2.5;
  if (!p?.alive || p.bike || p.balloon || (!beat && !near)) {
    return null;
  }
  const result = beat?.result;
  const label = input === 'pad' ? 'A' : input === 'touch' ? 'jump' : 'Space';
  const contact = p.trampoline?.origin != null;
  const ticks = contact ? (matPhase ?? p.trampoline.ticks) : 0;
  const title = 'hold ' + label;
  const state = contact ? '' : result === 'good' ? 'full' : result === 'miss' ? '' : result || '';
  return {title, state, contact, ticks, load:beat?.load || 0};
}
export function bounceChart(cue, at, W, H, U) {
  const {release} = TRAMPOLINE_TIMING;
  const charcoal = 0x18252d, green = 0x74dfac, gold = 0xffc66a, white = 0xf3f1df;
  const bar = at.w - 4 * U, ink = cue.state === 'full' ? green : gold;
  return model(({ rect, small }) => {
    const pixel = (x, y, w, h, color, depth = 0.000002) =>
      rect(W / 2 - at.x - x - w, H / 2 - at.y - y - h, depth, w, h, color);
    const text = (s, x, y, color) => small(s, at.x + x - W / 2, H / 2 - at.y - y, 0.000001, U, color);
    pixel(0, 0, at.w, at.h, charcoal, 0.000004);
    text(cue.title, 2 * U + (smallWidth(cue.title) * U) / 2, 3 * U, white);
    text(cue.state, at.w - 2 * U - (smallWidth(cue.state) * U) / 2, 3 * U, ink);
    const gx = 2 * U,
      gy = 14 * U;
    pixel(gx, gy, bar, 3 * U, 0x556673, 0.000003);
    const atTick = tick => gx + Math.round((bar - U) * Math.min(1, tick / release));
    if (cue.contact && cue.load) pixel(gx, gy, bar * cue.load, 3 * U, green);
    if (cue.contact) pixel(atTick(cue.ticks), gy - 3 * U, U, 9 * U, white, .000001);
  });
}
