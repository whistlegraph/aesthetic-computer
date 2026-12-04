import { model, tint } from './paint.mjs';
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
const skins = colors.map(color => model(({ quad, box }) => {
  const point = (ring, column) => {
    const lat = -Math.PI / 2 + ring * Math.PI / 12, lon = column * Math.PI / 8;
    const radius = Math.cos(lat) * (0.94 + 0.10 * Math.sin(lat));
    return [radius * Math.cos(lon), Math.sin(lat), radius * Math.sin(lon)];
  };
  for (let band = 0; band < 12; band++) for (let sector = 0; sector < 16; sector++) {
    const normal = point(band + 0.5, sector + 0.5);
    const light = Math.max(0, -0.48 * normal[0] + 0.67 * normal[1] - 0.55 * normal[2]);
    const ink = light > 0.91 ? 0xfff3df : tint(color, 0.54 + 0.46 * light);
    quad(point(band, sector), point(band + 1, sector), point(band + 1, sector + 1), point(band, sector + 1), ink);
  }
  box(0, -1.01, 0, 0.10, 0.12, 0.10, color);
}));
// Retained film frames can reference the same mesh. Keep each shape immutable.
const shapes = skins.map(skin => new Map([[0, skin]]));
function envelope(b) {
  const color = b.id % skins.length;
  const step = Math.round((b.squash || 0) * 64);
  const cache = shapes[color];
  if (cache.has(step)) return cache.get(step);
  const { horizontal, vertical } = balloonRadii({ r: 1, squash: step / 64 });
  const mesh = skins[color].slice();
  for (let i = 0; i < mesh.length; i += 6) {
    mesh[i] *= horizontal;
    mesh[i + 1] *= vertical;
    mesh[i + 2] *= horizontal;
  }
  cache.set(step, mesh);
  return mesh;
}
const thread = model(({ box }) => box(0, 0, 0.5, 0.10, 0.10, 1, 0xffe9a6, 0xa17e52, 0xf9df99));
const base = model(({ box }) => {
  box(0, 0.13, 0, 1.9, 0.26, 1.55, 0x426073, 0x253a4a, 0x2d475b);
  box(0, 0.51, 0, 1.45, 0.5, 1.12, 0xffb54e, 0xc86937, 0xff974c);
  box(0, 0.82, 0, 0.54, 0.13, 0.52, 0x426073, 0x253a4a, 0x2d475b);
  box(0, 0.94, 0, 0.18, 0.12, 0.18, 0xffeb9d);
});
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
