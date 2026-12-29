// Taprax, 26.12.28
// The stage the taprax games share: rax's own renderer (rax/lens-host.mjs:
// WebGPU, or WebGL 2 where there is none) run in the piece worker and shown
// through `hd()`, behind a film camera. A camera here has a place, a focal
// length, a stop and a focus distance, so what is off the focus blurs as it
// does in a lens; and it has weight, so it glides to where a game wants it.

import { stage } from "./onebut-art.mjs?v=45db1fe3c5e0";

const { atan, exp, hypot, min, max, round, cos, sin, PI } = Math;

// The renderer outlives a piece: the next game finds it warm, and the camera
// where the last one left it.
const kept = (globalThis.acTaprax ||= {});
const widest = 1600; // The most pixels across the world is drawn at.

async function load() {
  const [lens, gl, { Projector }, { model }] = await Promise.all(
    ["lens-host", "lens-host-gl", "project", "paint"].map((name) => import(`${location.origin}/rax/${name}.mjs`)));
  for (const [name, Scene] of [["WebGPU", lens.LensScene3D], ["WebGL 2", gl.LensScene3DGL]]) {
    const canvas = new OffscreenCanvas(640, 360);
    try {
      kept.host = await Scene.create(canvas, { maxTriangles: 32768, shadows: false });
      Object.assign(kept, { canvas, backend: name });
      break;
    } catch (err) {
      console.warn(`🧊 taprax: no ${name}: ${err.message}`);
    }
  }
  if (!kept.host) throw new Error("no renderer");
  if (kept.host.optics) kept.host.optics.worldGlass = false;
  kept.projector = new Projector(kept.host.scene);
  kept.projector.card = true;
  kept.model = model;
  console.log(`🧊 taprax drawn by ${kept.backend}`);
}

// Ask for the renderer. It is asked for once, however many games open it.
export function open() {
  if (!kept.host && !kept.failed) kept.cold = true; // A game has begun before there was a picture.
  kept.opening ||= load().catch((err) => {
    kept.failed = err.message;
    console.warn(`🧊 taprax failed: ${err.stack || err.message}`);
  });
}

export const ready = () => !!kept.host;
export const failed = () => kept.failed;
// True once, when the renderer has come in after a game began without it: that game starts over, seen.
export const arrived = () => !!kept.cold && !!kept.host && !(kept.cold = false);

// A shape for `draw`, built once: `build` gets rax's `{ box, quad, tri, text }`
// (rax/paint.mjs `model`), with colors as 0xRRGGBB.
export const shape = (build) => kept.model(build).slice();

// A color between two, for a shaded face.
export const blend = (a, b, t) => {
  const mix = (shift) => round(((a >> shift) & 255) + (((b >> shift) & 255) - ((a >> shift) & 255)) * t) << shift;
  return mix(16) | mix(8) | mix(0);
};

// 🧩 Solids rax's `box` does not make, each for a `build`: `spot` is its
// middle, `r` its radius and `h` its height.
export function prism({ quad, tri }, [x, y, z], r, h, sides, color, { top = color, turn = 0, taper = 1 } = {}) {
  const ring = (rr, yy) => Array.from({ length: sides }, (_, i) => {
    const a = turn + (i / sides) * 2 * PI;
    return [x + cos(a) * rr, yy, z + sin(a) * rr];
  });
  const low = ring(r, y - h / 2), high = ring(r * taper, y + h / 2);
  for (let i = 0; i < sides; i++) {
    const j = (i + 1) % sides;
    quad(low[j], low[i], high[i], high[j], blend(color, 0x000000, 0.12 + 0.3 * (0.5 + 0.5 * cos(turn + ((i + 0.5) / sides) * 2 * PI + 2.2))));
    tri(high[i], high[j], [x, y + h / 2, z], top);
    tri(low[j], low[i], [x, y - h / 2, z], blend(color, 0x000000, 0.5));
  }
}

// A five-pointed star standing up, `d` thick, facing along z.
export function star({ quad, tri }, [x, y, z], r, d, color) {
  const rim = Array.from({ length: 10 }, (_, i) => {
    const a = PI / 2 + (i / 10) * 2 * PI, rr = i % 2 ? r * 0.45 : r;
    return [x + cos(a) * rr, y + sin(a) * rr];
  });
  for (let i = 0; i < 10; i++) {
    const [ax, ay] = rim[i], [bx, by] = rim[(i + 1) % 10];
    tri([ax, ay, z - d / 2], [bx, by, z - d / 2], [x, y, z - d], blend(color, 0xffffff, i % 2 ? 0.1 : 0.35));
    tri([bx, by, z + d / 2], [ax, ay, z + d / 2], [x, y, z + d], blend(color, 0x000000, 0.2));
    quad([ax, ay, z - d / 2], [ax, ay, z + d / 2], [bx, by, z + d / 2], [bx, by, z - d / 2], blend(color, 0x000000, i % 2 ? 0.3 : 0.12));
  }
}

// A gem: two pyramids, base to base.
export function gem({ tri }, [x, y, z], r, h, color, sides = 6) {
  for (let i = 0; i < sides; i++) {
    const a = (i / sides) * 2 * PI, b = ((i + 1) / sides) * 2 * PI;
    const p = [x + cos(a) * r, y, z + sin(a) * r], q = [x + cos(b) * r, y, z + sin(b) * r];
    tri(p, q, [x, y + h / 2, z], blend(color, 0xffffff, 0.1 + 0.35 * (0.5 + 0.5 * cos(a + 2))));
    tri(q, p, [x, y - h / 2, z], blend(color, 0x000000, 0.15 + 0.3 * (0.5 + 0.5 * cos(a))));
  }
}

// A ball of rings, striped in two colors round its middle so a roll shows.
// `shade` darkens it toward its underside, for one that does not turn.
export function orb({ quad }, [x, y, z], r, color, { other = color, tall = 1, shade = 0.4, bands = 6, sides = 10 } = {}) {
  const at = (i, j) => {
    const v = (i / bands) * PI, u = (j / sides) * 2 * PI;
    return [x + sin(v) * cos(u) * r, y + cos(v) * r * tall, z + sin(v) * sin(u) * r];
  };
  for (let i = 0; i < bands; i++) for (let j = 0; j < sides; j++) {
    const ink = blend(blend(j % 2 ? other : color, 0xffffff, i ? 0 : 0.25), 0x000000, shade * (i / (bands - 1)) ** 1.5);
    quad(at(i, j), at(i, j + 1), at(i + 1, j + 1), at(i + 1, j), ink);
  }
}

// A floor of tiles round the middle, `n` each way, in two colors.
export function tiles({ box }, n, size, a, b, y = 0) {
  for (let i = -n; i <= n; i++) for (let j = -n; j <= n; j++)
    box(i * size, y - 0.05, j * size, size * 0.96, 0.1, size * 0.96, (i + j) % 2 ? a : b);
}

// A dusk all round, and lamps far off in it: out of focus, each is a soft disc.
export function dusk({ box, quad }, low = 0x5b2a6e, high = 0x0b0a1e, far = 34) {
  for (let i = 0; i < 16; i++) {
    const a = (i / 16) * 2 * PI, b = a + PI / 8, r = far * 1.1;
    const p = [cos(a) * r, sin(a) * r], q = [cos(b) * r, sin(b) * r];
    quad([p[0], -3, p[1]], [q[0], -3, q[1]], [q[0], 26, q[1]], [p[0], 26, p[1]], [low, low, high, high]);
  }
  for (let i = 0; i < 44; i++) {
    const a = i * 2.399963, r = far * (0.55 + 0.3 * (0.5 + 0.5 * sin(i * 37.719))), y = 0.6 + (0.5 + 0.5 * sin(i * 78.233)) * 8;
    box(cos(a) * r, y, sin(a) * r, 0.4, 0.4, 0.4, [0xffd60a, 0xff8fa3, 0x7ce2fe, 0xfff7c2][i % 4]);
  }
}

// 🎥 The film camera. `want` is where a game would have it:
//   eye, at    where it stands and what it looks at, [x, y, z] in metres
//   mm, stop   the lens: its focal length, and how far it is stopped down
//   focus      metres to what is sharp (the distance to `at`, when left out)
//   blur       how much bigger than a real lens's the blur is drawn
//   roll       a tilt of the horizon, in radians
//   rate       how fast it comes to all of this; `cut` makes it jump there
// It glides: each frame it comes a share of the way, so a move has no corner.
const circle = (mm, stop) => (mm * mm) / (1000 * stop) / 24 / 2; // (rax/view.mjs `filmCircle`: the thin lens's circle of confusion.)
const gaps = (a, b) => hypot(a[0] - b[0], a[1] - b[1], a[2] - b[2]);

function glide(want, dt) {
  const to = { mm: 35, stop: 2.8, roll: 0, blur: 1, ...want };
  to.focus ??= gaps(to.eye, to.at);
  if (!kept.pose || want.cut) kept.pose = { ...to, eye: [...to.eye], at: [...to.at] };
  const pose = kept.pose, k = 1 - exp(-dt * (want.rate ?? 5));
  for (const key of ["eye", "at"]) pose[key] = pose[key].map((v, i) => v + (to[key][i] - v) * k);
  for (const key of ["mm", "stop", "roll", "blur"]) pose[key] += (to[key] - pose[key]) * k;
  pose.focus = 1 / (1 / pose.focus + (1 / to.focus - 1 / pose.focus) * k); // A focus moves evenly by its closeness, as a lens's ring does.
  return pose;
}

// Draw rectangles on the hd layer as a piece's `ink` would: for the words,
// the beat row and the win and loss flash (onebut-art.mjs `frame`).
const inkOn = (ctx) => (...color) => {
  const [r, g = r, b = r, a = 255] = color.flat();
  ctx.fillStyle = `rgba(${round(r)},${round(g)},${round(b)},${a / 255})`;
  const pen = { box: (x, y, w, h) => (ctx.fillRect(x, y, w, h), pen), write: () => pen };
  return pen;
};

// One frame of a game. `draw(p, pose)` puts the shapes down with
// `p.draw(shape, x, y, z, yaw, pitch, scale, roll)`. Returns the stage the
// words go on, or null while there is no renderer (a preview, a first frame).
export function shot({ hd, screen }, want, draw, { sky = [0.05, 0.06, 0.11], sun = [0.4, 0.8, -0.45] } = {}) {
  const layer = kept.host && hd?.();
  if (!layer) return null;
  const { host, projector: p, canvas } = kept, now = performance.now();
  const dt = min(0.1, (now - (kept.then ?? now)) / 1000);
  kept.then = now;
  const w = min(widest, round(layer.width * layer.scale)), h = max(1, round((w * layer.height) / layer.width));
  if (canvas.width !== w || canvas.height !== h) host.resize(w, h);
  const pose = glide(want, dt), [ex, ey, ez] = pose.eye, [tx, ty, tz] = pose.at;
  host.beginFrame();
  p.camera({ x: ex, y: ey, z: ez }, { x: tx, y: ty, z: tz }, w / h, pose.roll, (2 * atan(12 / pose.mm) * 180) / PI);
  p.frame();
  draw(p, pose);
  const axis = (v) => [p.right, p.up, p.forward].map((row) => row.reduce((sum, part, i) => sum + part * v[i], 0));
  const far = hypot(...sun);
  host.present({
    clear: [...sky, 1],
    lens: {
      sx: p.sx, sy: p.sy, wide: 1, lens: 0, aa: 1, over: 1, mist: 0, still: true, fovea: 0, time: now / 1000,
      focus: pose.focus, dof: min(6, (2.8 / pose.stop) * (pose.mm / 30)), bokeh: circle(pose.mm, pose.stop) * pose.blur,
    },
    metal: { layer: 6, up: axis([0, 1, 0]), east: axis([1, 0, 0]), shift: [0, 0], power: 0.94, lamp: axis(sun.map((part) => part / far)), seaEye: [ex, ey, ez], zenith: [0.52, 0.7, 0.87] },
  });
  layer.ctx.drawImage(canvas, 0, 0, layer.width, layer.height);
  return stage({ screen, ink: inkOn(layer.ctx) });
}
