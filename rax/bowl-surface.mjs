// A continuous grid from the flat court up the bank and out onto the walk.
// For ground radius r, one metre along a contour spans q/r metres on the
// map. One metre uphill must span the same distance. On each cone ds = t dr,
// so dq/ds = q/r gives q = q0 (r/r0)^t. Only the bank needs a power.
import { BOWL_COURT, BOWL_LIP, bowlHeight, bowlRings } from './skate-bowl.mjs';

export const PAINT_HALF = 14;
const rings = bowlRings(PAINT_HALF);
const bands = [];
let factor = 1, extra = 0;
for (let i = 2; i < rings.length - 1; i++) {
  const a = rings[i-1], b = rings[i];
  const rise = bowlHeight(b,0,PAINT_HALF) - bowlHeight(a,0,PAINT_HALF);
  const t = Math.hypot(b-a, rise) / (b-a);
  const start = factor, base = extra;
  factor *= (b/a) ** (t-1);
  extra += (b-a) * (t-1);
  bands.push({a, b, t, start, base, sin:rise/(t*(b-a)), mapEnd:b*factor, runEnd:b+extra});
}
export const RIM_SCALE = factor;

// Multiply both ground coordinates by this number to get map coordinates.
export function paintScale(r) {
  if (r <= BOWL_COURT) return 1;
  if (r < BOWL_LIP) for (const p of bands)
    if (r <= p.b) return p.start * (r/p.a) ** (p.t-1);
  return RIM_SCALE;
}

// Grout sits 25 mm below the nominal surface. On a steep bank almost
// all of that displacement is along the face. Project it onto the slope.
export function stoneScale(r, y) {
  const k = paintScale(r);
  if (r <= BOWL_COURT || r >= BOWL_LIP-1e-8) return k;
  const dy = y-bowlHeight(r,0,PAINT_HALF);
  if (dy) for (const p of bands) if (r <= p.b) return k*(1+dy*p.sin/r);
  return k;
}

// Inverse for the centres of paint pixels, including the flat coping.
export function groundScale(q) {
  if (q <= BOWL_COURT) return 1;
  if (q < BOWL_LIP*RIM_SCALE) for (const p of bands)
    if (q <= p.mapEnd) return (q/(p.a*p.start)) ** (1/p.t-1) / p.start;
  return 1/RIM_SCALE;
}

// Physical distance is distinct from map distance. A brush or a drip
// travels in metres over the surface, even across changes of slope.
export function extraRun(r) {
  if (r <= BOWL_COURT) return 0;
  for (const p of bands) if (r <= p.b) return p.base + (r-p.a)*(p.t-1);
  return extra;
}

export function radiusAtRun(s) {
  if (s <= BOWL_COURT) return s;
  for (const p of bands) if (s <= p.runEnd) return p.a + (s-p.a-p.base)/p.t;
  return s-extra;
}

// The mesh carries surface UVs. Only world effects such as the tide,
// reflection and landing clock need the inverse in the fragment shader.
export function groundScaleShader(wgsl) {
  const head = wgsl ? 'fn groundScale(q: f32) -> f32' : 'float groundScale(float q)';
  const steps = bands.map(p =>
    `if (q <= ${p.mapEnd}) { return ${(1/p.start).toFixed(12)} * pow(q * ${1/(p.a*p.start)}, ${1/p.t-1}); }`);
  return `${head} {
    if (q <= ${BOWL_COURT}) { return 1.; }
    if (q >= ${BOWL_LIP*RIM_SCALE}) { return ${1/RIM_SCALE}; }
    ${steps.join('\n    ')}
    return ${1/RIM_SCALE};
  }`;
}
