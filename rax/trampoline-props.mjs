import { model, tint } from './paint.mjs';
import { TRAMPOLINE, trampolineHeight } from './trampoline.mjs';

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
    for (const other of [-1, 1]) {
      const fx = sign * (rim - 0.15),
        fz = other * (rim - 0.15);
      box(fx, 0.31, fz, 0.095, 0.58, 0.095, steel, foot);
      box(fx, 0.05, fz, 0.24, 0.09, 0.24, foot);
    }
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
