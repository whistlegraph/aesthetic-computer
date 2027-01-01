// 🌃 Neon (2026-12-20, @jeffrey: "can we color the graphics / symbols and
// and other triggerables on the side of the raxbowl in the evening more
// visibly so they have more leds on the front like neon signs advertising
// themselves more?"). After sunset everything in the bank that a press
// starts lights as an LED sign: its own picture redrawn as a matrix of lit
// dots in front of the carving, a ring of bulbs round its edge, one in
// three dark and the gap chasing round, and a tube of coloured light along
// the ring. Each sign strikes at its own share of the stars (sky.mjs), so
// they come on one by one through dusk, and a sign that has just struck
// flickers for a second. By day nothing changes. Reduced motion keeps the
// lights and holds the ring still.
//
// The dots are screens (project.mjs): their colour is shown as it is, never
// lit or shaded, and the GPU lens lets their light fall a little way out.
// The tube is the light volumes' (light-volume.mjs), so it costs no faces.
// A sign is one mesh, drawn with the face it hangs on and moved as that
// face moves (neonDrawer), so a stone that is pressed or slides away takes
// its sign along.
import { model, rgb } from './paint.mjs';
import { screen } from './project.mjs';

// The bulbs' colour, and `ink` for a carving cut in the stone's own grey.
// A coloured carving keeps its own colours, turned up.
export const NEON = Object.freeze({
  soccer: { ring: 0xffc43a, ink: 0x6bffd2 }, // Raxball's gold and mint
  flower: { ring: 0xff3fae, ink: 0xffe35a },
  'flying-heads': { ring: 0xff3348 },
  saber: { ring: 0xe6eeff }, // (white bulbs: the ice saber is cyan)
  campfire: { ring: 0xe84e22, ink: 0xff903a },
  obby: { ring: 0xb06cff, ink: 0xff70d6 },
  rocket: { ring: 0xff8a2b },
  jungle: { ring: 0x5cff6c },
  drawing: { ring: 0xffd84a },
  'pool-panel': { ring: 0x4fe2ff },
  'oskie-panel': { ring: 0xff6ad5 },
  'no-paint': { ring: 0xfff06a },
  'foundry-zombies': {ring:0x8dff78},
  'silt-zombies': {ring:0x8dff78},
  blackout: {ring:0xd495ff},
});
const ORDER = Object.keys(NEON);

const SIGNS = new WeakMap();
export const signOf = (mesh) => SIGNS.get(mesh);
// Hang `sign` on each mesh that shows that face.
export function hang(sign, ...meshes) {
  for (const mesh of meshes) SIGNS.set(mesh, sign);
  return sign;
}

// A colour `k` of the way up from the night's own dark.
const shade = (c, k) => [16, 8, 0].reduce((o, s) => o | (Math.round(10 + (((c >> s) & 255) - 10) * k) << s), 0);
const STEP = 190, WARM = 1100; // ms a chase step; how long a struck sign flickers
// Past FAR metres a sign's picture is drawn with half as many dots each way:
// there they are a pixel or two apiece, and a bowl of signs is a quarter
// the faces. (The dots are projected in the page every frame, as screens
// are, so faces are what a sign costs.)
const FAR = 12;
const hash = (n) => { const s = Math.sin(n * 12.9898) * 43758.5453; return s - Math.floor(s); };
let madeAt = -1; // (the frame a sign last made a mesh in: one a frame, so a dusk of signs striking at once costs no long frame)
// A sign: `build(mesh, k, far)` draws it, `tube()` gives the line its light
// runs along (or null), `centre` is where it is. Meshes are made the first
// time they are wanted: one for each step of the chase and one held still,
// near and far. It strikes when the stars pass its own mark, 0.06 to 0.3
// of the way to full night.
function sign(name, build, tube, ink, centre) {
  const meshes = [], at = 0.06 + 0.024 * ORDER.indexOf(name), seed = ORDER.indexOf(name) + 1;
  let was = false, struck = 0, line;
  return {
    name, centre,
    frame(level, now, still, far) {
      const on = level > at;
      if (on && !was) struck = now;
      was = on;
      if (!on) return null;
      const age = now - struck;
      if (!still && age < WARM && hash(Math.floor(age / 55) + 31 * seed) < 0.7 * (1 - age / WARM)) return null;
      const k = (still ? 3 : Math.floor(now / STEP) % 3) + (far ? 4 : 0);
      if (!meshes[k]) {
        if (madeAt === now) return meshes.find(Boolean) || null; // (another step or size of it meanwhile)
        madeAt = now;
        // Each chase step is a fixed set of opaque bulbs at its own depth.
        meshes[k] = screen(model((mesh) => build(mesh, k & 3, far)), true);
      }
      return meshes[k];
    },
    tube: () => (line ??= tube && { points: tube(), rgb: rgb(ink) }),
  };
}

// Bulbs evenly round a closed outline (points in the world), squares lying
// in the outline's plane. Bulb i is dark when i % 3 === k (k = 3: all lit).
function bulbs(quad, outline, k, ink, spacing = 0.23, size = 0.04) {
  const n = outline.length, lengths = [];
  let total = 0;
  for (let i = 0; i < n; i++) {
    const a = outline[i], b = outline[(i + 1) % n];
    lengths.push((total += Math.hypot(b[0] - a[0], b[1] - a[1], b[2] - a[2])));
  }
  // Newell's normal: the outline may be any polygon in any plane.
  const normal = [0, 0, 0];
  for (let i = 0; i < n; i++) {
    const a = outline[i], b = outline[(i + 1) % n];
    normal[0] += (a[1] - b[1]) * (a[2] + b[2]);
    normal[1] += (a[2] - b[2]) * (a[0] + b[0]);
    normal[2] += (a[0] - b[0]) * (a[1] + b[1]);
  }
  const count = Math.max(6, Math.round(total / spacing));
  let seg = 0;
  for (let i = 0; i < count; i++) {
    if (k < 3 && i % 3 === k) continue;
    const s = ((i + 0.5) * total) / count;
    while (lengths[seg] < s) seg++;
    const a = outline[seg], b = outline[(seg + 1) % n], start = seg ? lengths[seg - 1] : 0;
    const t = (s - start) / (lengths[seg] - start || 1);
    const p = a.map((v, j) => v + (b[j] - v) * t);
    const along = b.map((v, j) => v - a[j]), side = [
      normal[1] * along[2] - normal[2] * along[1],
      normal[2] * along[0] - normal[0] * along[2],
      normal[0] * along[1] - normal[1] * along[0]];
    const la = Math.hypot(...along) || 1, ls = Math.hypot(...side) || 1;
    const corner = (x, y) => p.map((v, j) => v + (along[j] / la) * x * size + (side[j] / ls) * y * size);
    quad(corner(-1, -1), corner(1, -1), corner(1, 1), corner(-1, 1), ink);
  }
}

// A carving's colour as a lamp: the stone's grey becomes `ink`, anything
// too dark to be a light goes out, and the rest is turned up to full.
function lamp(r, g, b, ink) {
  const hi = Math.max(r, g, b), lo = Math.min(r, g, b);
  if (hi - lo < 0.06 && ink != null) return ink;
  if (0.3 * r + 0.59 * g + 0.11 * b < 0.14) return null;
  const k = 255 / hi;
  return (Math.round(r * k) << 16) | (Math.round(g * k) << 8) | Math.round(b * k);
}

// The marks cut in a stone face (`plane`: stone-plug.mjs stonePlane) as LED
// dots on a grid `pitch` metres apart. `sources` are the lit face's meshes;
// only what stands proud of the face (`above`, a depth) is a mark.
function matrix(plane, sources, pitch, above, ink) {
  const cells = new Map(), marks = [];
  for (const source of sources) for (let i = 0; i < source.length; i += 18) {
    const corners = [0, 6, 12].map((o) => plane.local([source[i + o], source[i + o + 1], source[i + o + 2]]));
    if (corners.some(([, , d]) => d < above)) continue;
    const r = (source[i + 3] + source[i + 9] + source[i + 15]) / 3;
    const g = (source[i + 4] + source[i + 10] + source[i + 16]) / 3;
    const b = (source[i + 5] + source[i + 11] + source[i + 17]) / 3;
    marks.push({ corners, color: lamp(r, g, b, ink) });
  }
  if (!marks.length) return [];
  // Line the grid up with the carving's own edge, so a pixel picture puts
  // one dot on each of its squares.
  let u0 = Infinity, v0 = Infinity;
  for (const { corners } of marks) for (const [u, v] of corners) { u0 = Math.min(u0, u); v0 = Math.min(v0, v); }
  const edge = (a, b, u, v) => (b[0] - a[0]) * (v - a[1]) - (b[1] - a[1]) * (u - a[0]);
  for (const { corners: [a, b, c], color } of marks) {
    const i0 = Math.floor((Math.min(a[0], b[0], c[0]) - u0) / pitch), i1 = Math.floor((Math.max(a[0], b[0], c[0]) - u0) / pitch);
    const j0 = Math.floor((Math.min(a[1], b[1], c[1]) - v0) / pitch), j1 = Math.floor((Math.max(a[1], b[1], c[1]) - v0) / pitch);
    const turn = Math.sign(edge(a, b, c[0], c[1]));
    for (let i = i0; i <= i1; i++) for (let j = j0; j <= j1; j++) {
      // Nine looks inside each cell, so a stroke thinner than a dot still lights it.
      let hits = 0;
      for (let s = 0; s < 9; s++) {
        const u = u0 + (i + (s % 3 + 0.5) / 3) * pitch, v = v0 + (j + (Math.floor(s / 3) + 0.5) / 3) * pitch;
        if (turn * edge(a, b, u, v) >= 0 && turn * edge(b, c, u, v) >= 0 && turn * edge(c, a, u, v) >= 0) hits++;
      }
      if (!hits) continue;
      const key = i * 4096 + j, cell = cells.get(key);
      if (cell) { cell.hits += hits; cell.color = color; } else cells.set(key, { i, j, hits, color });
    }
  }
  const dots = [];
  for (const { i, j, hits, color } of cells.values())
    if (hits >= 2 && color != null) dots.push({ u: u0 + (i + 0.5) * pitch, v: v0 + (j + 0.5) * pitch, color });
  return dots;
}

// The LED sign for a stone in the bank: `faces` are the meshes that show it
// (each gets the sign), `lit` the meshes whose marks it shows. `bulbs:
// null` leaves the ring and its tube off (a saber's inlay is a sign of its own).
export function stoneSign(name, plane, faces, lit = [], { pitch = 0.06, depth = -0.021, above = -0.0295, ring = 0.79,
  bulbs: ringInk = NEON[name].ring, ink = NEON[name].ink } = {}) {
  const dots = [];
  return hang(sign(name, ({ quad, tri }, k, far) => {
    if (ringInk != null) {
      // A lightbox: the face behind the dots glows faintly in the ring's colour, so the sign reads as one shape from across the bowl.
      const back = plane.rim(0.9, depth - 0.003), middle = plane.point(0, 0, depth - 0.003), dim = shade(ringInk, 0.2);
      for (let i = 0; i < back.length; i++) tri(middle, back[i], back[(i + 1) % back.length], dim);
      bulbs(quad, plane.rim(ring, depth), k, ringInk);
    }
    const step = far ? 2 * pitch : pitch, size = 0.4 * step;
    for (const { u, v, color } of (dots[+far] ??= matrix(plane, lit, step, above, ink)))
      quad(plane.point(u - size, v + size, depth), plane.point(u + size, v + size, depth),
        plane.point(u + size, v - size, depth), plane.point(u - size, v - size, depth), color);
  }, ringInk != null && (() => plane.rim(ring, 0.06)), ringInk, plane.point(0, 0, 0)), ...faces);
}

// Bulbs only, round a screen's trim (bowl-walk.mjs stoneTrim's `ring`).
export function trimSign(name, ring, faces, size = 0.028 + 0.051) {
  const ink = NEON[name].ring, outline = ring(size, -0.014);
  const centre = [0, 1, 2].map((j) => outline.reduce((sum, p) => sum + p[j], 0) / outline.length);
  return hang(sign(name, ({ quad }, k) => bulbs(quad, outline, k, ink), () => ring(size, -0.06), ink, centre), ...faces);
}

// A draw that also draws the sign hung on what it draws, at the same place.
// One per view: point it at the frame's draw with `set`. (Signs are only
// ever moved, never turned, so the tube takes the place alone.) `far`: the
// distance past which a sign's picture is coarse (0: always).
export function neonDrawer({ far: distance = FAR } = {}) {
  let inner = null, level = 0, now = 0, still = false, volumes = null, eye = null;
  const a = [0, 0, 0], b = [0, 0, 0];
  const glow = (mesh, x = 0, y = 0, z = 0, yaw, pitch, scale, roll, shadow) => {
    inner(mesh, x, y, z, yaw, pitch, scale, roll, shadow);
    const sign = level > 0 ? SIGNS.get(mesh) : null;
    if (!sign) return;
    const c = sign.centre, far = !eye || (c[0] + x - eye.x) ** 2 + (c[1] + y - eye.y) ** 2 + (c[2] + z - eye.z) ** 2 > distance * distance;
    const lit = sign.frame(level, now, still, far);
    if (!lit) return;
    inner(lit, x, y, z, yaw, pitch, scale, roll, false);
    const tube = volumes && volumes.quality < 2 && sign.tube();
    if (!tube) return;
    const { points, rgb } = tube;
    for (let i = 0; i < points.length; i++) {
      const p = points[i], q = points[(i + 1) % points.length];
      a[0] = p[0] + x; a[1] = p[1] + y; a[2] = p[2] + z;
      b[0] = q[0] + x; b[1] = q[1] + y; b[2] = q[2] + z;
      volumes.line(a, b, 0.13, rgb, 0.32);
    }
  };
  glow.set = (draw, l, n, s, v, e) => { inner = draw; level = l; now = n; still = s; volumes = v; eye = e; return glow; };
  return glow;
}
