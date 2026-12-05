import { model, smallWidth, tint } from './paint.mjs';
import {
  TRAMPOLINE,
  TRAMPOLINE_BEAT,
  TRAMPOLINE_STEPS,
  TRAMPOLINE_POSTS,
  trampolineHeight,
} from './trampoline.mjs';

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
export function drawTrampoline(draw, state) {
  draw(chassis, x, 0, z);
  draw(trampolineMat(state), x, 0, z, 0, 0, 1, 0, false);
}

// The bead uses fractional room time. Its bed follows the local player's cloth contact.
export function bounceCue(p, input, memory, matPhase) {
  const beat = p?.trampolineBeat;
  const near =
    p?.alive &&
    !p.bike &&
    !p.balloon &&
    Math.abs(p.x - x) < half + 0.35 &&
    Math.abs(p.z - z) < half + 0.35 &&
    p.y >= height + 1.0 &&
    p.y < height + 2.5;
  if (!p?.alive || p.bike || p.balloon || (!beat && !near)) {
    memory.launch = 0;
    memory.change = '';
    memory.phase = '';
    return null;
  }
  if (memory.life !== p.life) {
    memory.life = p.life;
    memory.launch = 0;
    memory.change = '';
  }
  const phase = beat?.phase || 'ready',
    result = beat?.result;
  if (phase === 'rise' && memory.phase !== 'rise' && beat.launch > 0) {
    const delta = beat.launch - (memory.launch || 0);
    memory.change = !memory.launch ? '' : Math.abs(delta) < 0.05 ? 'level' : delta > 0 ? 'higher' : 'lower';
    memory.launch = beat.launch;
  }
  memory.phase = phase;
  const inAir = phase === 'rise' || phase === 'fall';
  const contact = ['compress', 'push', 'release'].includes(phase);
  const label = input === 'pad' ? 'A' : input === 'touch' ? 'jump' : 'Space';
  const groove = beat?.groove, period = TRAMPOLINE_BEAT.period;
  const cursor = Number.isFinite(matPhase) ? matPhase : groove?.tick;
  const title = groove ? label + ' on beat' : label + ' jump';
  const count = groove ? 1 + Math.floor(cursor/period)%TRAMPOLINE_BEAT.bar : 0;
  const recent = groove && groove.tick-groove.lastTap < period*.7;
  const state = !groove ? 'ready' : recent && groove.judged
    ? (groove.judged === 'double' ? 'one tap' : groove.judged)
    : memory.change ? count + ' / ' + memory.change : String(count);
  return {
    title, state, phase, result, groove, count, cursor,
    sag: Math.max(0,Math.min(1,(height-(p.trampoline?.top ?? height))/.55)),
    progress: Math.max(0, Math.min(1, beat?.progress || 0)),
    inAir,
    contact,
  };
}
export function bounceChart(cue, at, W, H, U) {
  const {period,window,bar:beats} = TRAMPOLINE_BEAT;
  const charcoal = 0x18252d,
    green = 0x74dfac,
    gold = 0xffc66a,
    white = 0xf3f1df;
  const bar = at.w - 4 * U,
    ink = cue.groove?.judged === 'good' ? green : gold;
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
    if (!cue.groove) return;
    const spacing = bar/3.5, strike = gx+Math.round(spacing*.65), radius = Math.round(spacing*window/period);
    pixel(strike-radius,gy-2*U,2*radius+U,7*U,0x345d50);
    pixel(strike,gy-3*U,U,8*U,green,.000001);
    const beat = cue.cursor/period, first = Math.floor(beat);
    // A falling bead meets the strike line on the audible beat. The cloth
    // depresses beneath it on contact and relaxes as the note travels away.
    const cycle=beat-first, height=4*cycle*(1-cycle);
    const squash=(1-height)**3, load=cue.sag;
    const sag=Math.round((squash+load)*U);
    pixel(strike-4*U,gy+3*U,9*U,U,0x345d50);
    pixel(strike-2*U,gy+3*U+sag,5*U,U,green);
    const beadW=U*(3+2*squash), beadH=U*(3-squash);
    pixel(strike-beadW/2,gy-6*U*height-beadH,beadW,beadH,green,.0000008);
    for (let n=first; n<=first+4; n++) {
      const x = strike + Math.round((n-beat)*spacing);
      if (x<gx || x>gx+bar-3*U) continue;
      const major = n%beats===0;
      pixel(x-U,gy-(major?2:1)*U,3*U,(major?6:4)*U,major?gold:white,.000001);
    }
  });
}
