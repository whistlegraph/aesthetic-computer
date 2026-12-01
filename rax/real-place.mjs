// 🗺️ A real place drawn as rax draws its own: the land's height as a grid,
// each building raised from its footprint, the streets laid on the land
// (bin/osm-place.mjs makes the data; 2026-11-30, @jeffrey). Flat colours,
// lit by the side a face turns to, as the rest of rax is.
import { model, tint } from './paint.mjs';
import { keyOf } from './textures.mjs';

const SUN = { x: -0.45, y: 0.8, z: 0.4 }; // (from the south-west, high)
const light = (nx, ny, nz) => 0.62 + 0.38 * Math.max(0, nx * SUN.x + ny * SUN.y + nz * SUN.z);
const WALL = { house: 0xe8d2b0, residential: 0xe2cba8, apartments: 0xd9c2a4, garage: 0xc9bba6, commercial: 0xd6d0c4, retail: 0xd6d0c4, school: 0xd8b48a, church: 0xe6e0d0, industrial: 0xbcb6ac };
const ROOF = 0x9c6b52, LAND = 0x7c8a4e, LAND_HIGH = 0xa5a66a, ROAD = 0x4d4f57, PATH = 0xb7ab92, GLASS = 0x3c4656, WHITE = 0xffffff;
const TOWER = 0x8f9bab, TOWER_TOP = 0x6d7685, FAR_LAND = 0x9a9578;
const STOREY = 3.2, WINDOW = { w: 1.1, h: 1.3, sill: 0.9, every: 3.2 };

// Ear clipping: a footprint (counter-clockwise, no holes) into triangles.
export function triangulate(ring) {
  const pts = area(ring) < 0 ? [...ring].reverse() : [...ring], out = [];
  const idx = pts.map((_, i) => i);
  const cross = (a, b, c) => (b[0] - a[0]) * (c[1] - a[1]) - (b[1] - a[1]) * (c[0] - a[0]);
  const within = (p, a, b, c) => cross(a, b, p) >= 0 && cross(b, c, p) >= 0 && cross(c, a, p) >= 0;
  for (let guard = 0; idx.length > 3 && guard < 4 * pts.length * pts.length; guard++) {
    let clipped = false;
    for (let k = 0; k < idx.length; k++) {
      const i = idx[(k + idx.length - 1) % idx.length], j = idx[k], l = idx[(k + 1) % idx.length];
      const a = pts[i], b = pts[j], c = pts[l];
      if (cross(a, b, c) <= 1e-9) continue;
      if (idx.some((m) => m !== i && m !== j && m !== l && within(pts[m], a, b, c))) continue;
      out.push([a, b, c]); idx.splice(k, 1); clipped = true; break;
    }
    if (!clipped) break; // (a footprint that crosses itself: what is left is fanned)
  }
  for (let k = 1; k + 1 < idx.length; k++) out.push([pts[idx[0]], pts[idx[k]], pts[idx[k + 1]]]);
  return out;
}
const area = (ring) => ring.reduce((s, [x, z], i) => { const [x2, z2] = ring[(i + 1) % ring.length]; return s + x * z2 - x2 * z; }, 0) / 2;

// The land's height at (x, z), from the grid.
export function landAt(grid, x, z) {
  const { step, cols, rows, x0, z0, heights } = grid;
  const fc = Math.min(cols - 1.001, Math.max(0, (x - x0) / step)), fr = Math.min(rows - 1.001, Math.max(0, (z - z0) / step));
  const c = Math.floor(fc), r = Math.floor(fr), u = fc - c, v = fr - r, h = (i, j) => heights[j * cols + i];
  return (h(c, r) * (1 - u) + h(c + 1, r) * u) * (1 - v) + (h(c, r + 1) * (1 - u) + h(c + 1, r + 1) * u) * v;
}

// `base`: where the place's pictures are (…/places/<name>/), for a place with
// a picture from above. Returns { model, keys }: the keys are its textures,
// which the view keeps asked for (view.mjs realPlace).
export function placeModel(place, base = null) {
  const { grid, buildings = [], roads = [], aerial = null, far = null, skyline = [] } = place;
  const { step, cols, rows, x0, z0, heights } = grid;
  const lo = Math.min(...heights), hi = Math.max(...heights);
  const photo = aerial && base ? aerial : null, keys = [];
  const tileKey = photo ? Array.from({ length: photo.rows * photo.cols }, (_, i) => {
    const key = keyOf(`url:${new URL(`aerial-${Math.floor(i / photo.cols)}-${i % photo.cols}.jpg`, base).href}`);
    keys.push(key); return key;
  }) : null;
  // The picture under (x, z): its texture and where in it, top of the picture to the north.
  const wear = (pts) => {
    if (!photo) return null;
    const cx = pts.reduce((s, p) => s + p[0], 0) / pts.length, cz = pts.reduce((s, p) => s + p[2], 0) / pts.length;
    const c = Math.min(photo.cols - 1, Math.max(0, Math.floor((cx - photo.x0) / photo.tile))), r = Math.min(photo.rows - 1, Math.max(0, Math.floor((cz - photo.z0) / photo.tile)));
    const tx = photo.x0 + c * photo.tile, tz = photo.z0 + r * photo.tile;
    return { texture: tileKey[r * photo.cols + c], uv: pts.map((p) => [(p[0] - tx) / photo.tile, 1 - (p[2] - tz) / photo.tile]) };
  };
  const made = model(({ tri, quad }) => {
    // The land: two triangles a cell, coloured by height and lit by slope.
    const P = (c, r) => [x0 + c * step, heights[r * cols + c], z0 + r * step];
    for (let r = 0; r + 1 < rows; r++) for (let c = 0; c + 1 < cols; c++) {
      const a = P(c, r), b = P(c + 1, r), d = P(c, r + 1), e = P(c + 1, r + 1);
      for (const [p, q, s] of [[a, d, b], [b, d, e]]) {
        const ux = q[0] - p[0], uy = q[1] - p[1], uz = q[2] - p[2], vx = s[0] - p[0], vy = s[1] - p[1], vz = s[2] - p[2];
        let nx = uy * vz - uz * vy, ny = uz * vx - ux * vz, nz = ux * vy - uy * vx;
        const n = Math.hypot(nx, ny, nz) || 1; nx /= n; ny /= n; nz /= n;
        if (ny < 0) { nx = -nx; ny = -ny; nz = -nz; }
        const t = (p[1] + q[1] + s[1]) / 3;
        const w = wear([p, q, s]);
        tri(p, q, s, tint(w ? WHITE : mix(LAND, LAND_HIGH, (t - lo) / (hi - lo || 1)), light(nx, ny, nz)), w);
      }
    }
    // The land round about, out to the skyline, coarse, and not under the place itself.
    if (far) {
      const F = (c, r) => [far.x0 + c * far.step, far.heights[r * far.cols + c], far.z0 + r * far.step];
      for (let r = 0; r + 1 < far.rows; r++) for (let c = 0; c + 1 < far.cols; c++) {
        const a = F(c, r), e = F(c + 1, r + 1);
        if (Math.max(Math.abs(a[0]), Math.abs(e[0])) <= far.hole && Math.max(Math.abs(a[2]), Math.abs(e[2])) <= far.hole) continue;
        const b = F(c + 1, r), d = F(c, r + 1);
        tri(a, d, b, tint(FAR_LAND, 0.82)); tri(b, d, e, tint(FAR_LAND, 0.82));
      }
    }
    // The skyline: the city's tall buildings, glass grey, where they stand.
    for (const { ring, base, top } of skyline) {
      const pts = area(ring) < 0 ? [...ring].reverse() : ring;
      for (let k = 0; k < pts.length; k++) {
        const [ax, az] = pts[k], [bx, bz] = pts[(k + 1) % pts.length], len = Math.hypot(bx - ax, bz - az) || 1;
        quad([ax, base - 2, az], [bx, base - 2, bz], [bx, top, bz], [ax, top, az], tint(TOWER, light((bz - az) / len, 0, -(bx - ax) / len)));
      }
      for (const [a, b, c] of triangulate(pts)) tri([a[0], top, a[1]], [b[0], top, b[1]], [c[0], top, c[1]], TOWER_TOP);
    }
    // The streets: a ribbon each, laid a little over the land.
    for (const { path, width, kind } of photo ? [] : roads) { // (a picture from above has the streets in it)
      const w = width / 2, ink = ['footway', 'path', 'steps', 'cycleway'].includes(kind) ? PATH : ROAD;
      for (let k = 0; k + 1 < path.length; k++) {
        const [ax, az] = path[k], [bx, bz] = path[k + 1], len = Math.hypot(bx - ax, bz - az) || 1;
        const ox = (-(bz - az) / len) * w, oz = ((bx - ax) / len) * w, lift = 0.25;
        const y = (x, z) => landAt(grid, x, z) + lift;
        quad([ax - ox, y(ax - ox, az - oz), az - oz], [bx - ox, y(bx - ox, bz - oz), bz - oz], [bx + ox, y(bx + ox, bz + oz), bz + oz], [ax + ox, y(ax + ox, az + oz), az + oz], ink);
      }
    }
    // The buildings: walls round the footprint, from the land up, and a roof.
    for (const { ring, base, top, rise, kind } of buildings) {
      const wall = WALL[kind] || WALL.house, pts = area(ring) < 0 ? [...ring].reverse() : ring;
      for (let k = 0; k < pts.length; k++) {
        const [ax, az] = pts[k], [bx, bz] = pts[(k + 1) % pts.length], len = Math.hypot(bx - ax, bz - az) || 1;
        const nx = (bz - az) / len, nz = -(bx - ax) / len; // (outward, for a counter-clockwise ring)
        quad([ax, base - 1, az], [bx, base - 1, bz], [bx, top, bz], [ax, top, az], tint(wall, light(nx, 0, nz)));
        // 🪟 Windows, a row a storey, spaced along the wall (made up: the data has no windows).
        const floors = Math.max(1, Math.round((rise || top - base) / STOREY)), each = Math.floor(len / WINDOW.every);
        const lift = 0.04, glass = tint(GLASS, 0.75 + 0.25 * light(nx, 0, nz));
        for (let f = 0; f < floors && each > 0; f++) for (let k = 0; k < each; k++) {
          const t = (k + 0.5) / each, mx = ax + (bx - ax) * t + nx * lift, mz = az + (bz - az) * t + nz * lift;
          const hx = (((bx - ax) / len) * WINDOW.w) / 2, hz = (((bz - az) / len) * WINDOW.w) / 2;
          const y0 = Math.max(base, landAt(grid, mx, mz)) + f * STOREY + WINDOW.sill, y1 = y0 + WINDOW.h;
          if (y1 > top - 0.3) continue;
          quad([mx - hx, y0, mz - hz], [mx + hx, y0, mz + hz], [mx + hx, y1, mz + hz], [mx - hx, y1, mz - hz], glass);
        }
      }
      // The roof: as the picture from above has it, where there is one.
      for (const [a, b, c] of triangulate(pts)) {
        const tri3 = [[a[0], top, a[1]], [b[0], top, b[1]], [c[0], top, c[1]]], w = wear(tri3);
        tri(...tri3, w ? WHITE : tint(ROOF, light(0, 1, 0)), w);
      }
    }
  });
  return { model: made, keys };
}
function mix(a, b, t) {
  t = Math.max(0, Math.min(1, t));
  const ch = (s) => Math.round(((a >> s) & 255) * (1 - t) + ((b >> s) & 255) * t) << s;
  return ch(16) | ch(8) | ch(0);
}
