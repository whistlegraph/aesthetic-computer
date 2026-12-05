import { buildDispenser } from './stage-furniture.mjs';
import { model, tint } from './paint.mjs';
import { setSkin, SKIN_FLOATS, SMOOTH_SURFACE } from './skin.mjs';
import { BALLOON_NOZZLE, balloonRadii } from './balloons.mjs';

const colors = [0xff546e, 0x53dbfa, 0xffc533, 0xa189ff];
const scraps = colors.map(color => [0.08, 0.12, 0.16].map(size =>
  model(({ quad }) => {
    const a = [-size, 0, 0], b = [0, size * 0.6, 0], c = [size, 0, 0], d = [0, -size * 0.36, size * 0.32];
    quad(a, b, c, d, color);
    quad(d, c, b, a, tint(color, 0.72));
  })
));
export const balloonScraps = id => scraps[id % colors.length];
const BANDS = 16, SECTORS = 24;
const shapes = colors.map(() => new Map());
let surface;

// Rotate one meridian around Y. Pole vertices and the closing seam reuse the
// same samples, so both their positions and their light match exactly.
const profile = Array.from({length:BANDS + 1}, (_, ring) => {
  const lat = -Math.PI / 2 + ring * Math.PI / BANDS;
  const y = Math.sin(lat), c = ring === 0 || ring === BANDS ? 0 : Math.cos(lat);
  const taper = .94 + .10 * y;
  return {y, radius:c * taper, normalRadial:c, normalY:y * taper - .10 * c * c};
});
const circle = Array.from({length:SECTORS}, (_, k) => [Math.cos(k * 2 * Math.PI / SECTORS), Math.sin(k * 2 * Math.PI / SECTORS)]);
const lamp = [-.48,.67,-.55], lampLength = Math.hypot(...lamp);

function envelope(b) {
  const color = b.id % colors.length, cache = shapes[color];
  const step = Math.round(Math.max(-.2, Math.min(.43, b.squash || 0)) * 64);
  if (cache.has(step)) return cache.get(step);
  const {horizontal, vertical} = balloonRadii({r:1, squash:step / 64});
  const rings = profile.map(({y, radius, normalRadial, normalY}) => {
    // Inverse-transpose of the squash: the highlight follows the compressed shoulder.
    const radial = normalRadial / horizontal, ny = normalY / vertical;
    const length = Math.hypot(radial, ny);
    return circle.map(([cx, cz]) => {
      const light = Math.max(0, (radial * (cx * lamp[0] + cz * lamp[2]) + ny * lamp[1]) / (length * lampLength));
      const diffuse = .48 + .50 * light, gloss = .80 * Math.pow(light, 18);
      let ink = 0;
      for (const shift of [16,8,0]) {
        const dye = (colors[color] >> shift) & 255, shine = (0xfff3df >> shift) & 255;
        ink |= Math.round(dye * diffuse * (1 - gloss) + shine * gloss) << shift;
      }
      return {point:[radius * cx * horizontal, y * vertical, radius * cz * horizontal], ink};
    });
  });
  const shellTriangles = 2 * (BANDS - 1) * SECTORS;
  const mesh = model(({tri, box}) => {
    const face = (a,b,c) => tri(a.point,b.point,c.point,[a.ink,b.ink,c.ink]);
    for (let band = 0; band < BANDS; band++) for (let k = 0; k < SECTORS; k++) {
      const next = (k + 1) % SECTORS;
      const a = rings[band][k], b = rings[band+1][k], c = rings[band+1][next], d = rings[band][next];
      if (band < BANDS-1) face(a,b,c);
      if (band > 0) face(a,c,d);
    }
    box(0, -1.01*vertical, 0, .10*horizontal, .12*vertical, .10*horizontal, colors[color]);
  });
  // Frames recorded on a tape can hold an older squash. Reuse the immutable
  // mesh for each shape and one shared material table for every balloon.
  if (!surface) {
    surface = new Float32Array(mesh.length / 18 * SKIN_FLOATS).fill(-1);
    for (let t = 0; t < shellTriangles; t++) surface[t * SKIN_FLOATS] = SMOOTH_SURFACE;
  }
  setSkin(mesh, surface);
  cache.set(step, mesh);
  return mesh;
}
const thread = model(({ box }) => box(0, 0, 0.5, 0.10, 0.10, 1, 0xffe9a6, 0xa17e52, 0xf9df99));
const base = model(({ box }) => buildDispenser(box));
const blade = model(({ box }) => {
  box(0.19, 0, 0, 0.42, 0.045, 0.055, 0xe0eff7);
  for (const z of [-0.075, 0.075]) box(-0.12, 0, z, 0.20, 0.055, 0.045, 0xff4964);
  for (const x of [-0.23, -0.01]) box(x, 0, 0, 0.04, 0.055, 0.19, 0xff4964);
});
export function drawBalloons(draw, balloons, sinceCut) {
  const nozzle = BALLOON_NOZZLE;
  draw(base, nozzle.x, nozzle.y - 1, nozzle.z);
  const scissors = 0.13 + 0.36 * Math.min(1, Math.abs(sinceCut - 90) / 90);
  for (const sign of [-1, 1]) draw(blade, nozzle.x - 0.27, nozzle.y + sign * 0.027, nozzle.z, sign * scissors);
  for (const b of balloons) {
    draw(envelope(b), b.x, b.y, b.z, 0, 0, b.r, 0, false);
    const line = b.rope;
    for (let i = 1; i < line.length; i++) {
      const p = line[i - 1], q = line[i], dx = q[0]-p[0], dy = q[1]-p[1], dz = q[2]-p[2];
      const length = Math.hypot(dx, dy, dz);
      if (length > 0.001) draw(thread, ...p, Math.atan2(dx, dz), -Math.atan2(dy, Math.hypot(dx, dz)), length, 0, false);
    }
  }
}
