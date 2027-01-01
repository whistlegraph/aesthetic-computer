// Project/clamp at the camera near plane, then write directly into Oskiewar's
// reusable scene buffer. Every face and letter participates in the depth test.
import { projectRadio } from './radio-field.mjs';
import { bend, sight, hidden, depthRange, lensScale, lensWide, widest, ballOf, NEAR, FAR, SPLIT, SHARE } from './planet.mjs';
import { skinOf, SKIN_FLOATS, isObjectSurface, isPigmentSurface, GLASS_SURFACE, OCEAN_SURFACE } from './skin.mjs';
// 📺 Screens: models whose pixels are a picture shown, not a thing lit. The
// lens (lens-host.mjs) glazes them as the Prompt's paper is glazed.
const SCREENS = new WeakMap();
// A solid display can go with the opaque world. Overlaid and translucent
// screens keep the order in which the page submitted them.
export const screen = (made, solid = false) => (SCREENS.set(made, solid === true), made);
const isScreen = (made) => SCREENS.has(made);
const WORN = new WeakMap(); // 🧱 a skin's own texture keys, and the layers they stood on when last asked
const BOW = 0.006; // how far a straight edge may cut under the ball's round, in the picture (about a pixel and a half)
// 🧻 What lies flat on the land (the grass, a path a few millimetres over it,
// paint, the far land a little under it) is one thin layer on another. A
// straight edge cuts under the ball's round, and no two layers are cut into
// the same edges: so far off one dips through the other in stripes. Two
// things keep them in order. An edge of such a shape is halved until it cuts
// under by no more than THIN of how far the eye stands off the land there
// (so along the eye's line it is out by no more than THIN of the distance).
// And each corner within LAYER of the land is written a little nearer or
// farther than it is, by its height: a layer five millimetres up is nearer
// by twice THIN of its distance. Only depth moves; the picture does not.
const LAYER = 0.03, THIN = 0.002, PER_METRE = (2 * THIN) / 0.005;
// How much nearer (as a share of its distance) a corner `h` metres over the land is written: none from 4 cm up.
export const layerBias = (h) => (h < -LAYER || h > 0.04 ? 0 : h <= 0.02 ? PER_METRE * h : PER_METRE * (0.04 - h));
const SIZED = 8e-4; // twice the area in the picture over which a shape counts as something near (a mote does not)
// 🎨 A corner's own colour and place on a texture: r, g, b, u, v. Corners
// are records in one pool (no garbage made a frame), emptied for each
// triangle drawn; a corner made by cutting or halving takes the blend of
// the two it lies between, so a gradient and a texture run on unbroken.
const ATTR = 5, POOL = 65536;
function readCorners(A, vertices, i, skin, s, layer) {
  const worn = layer >= 0 || layer === GLASS_SURFACE || layer === OCEAN_SURFACE || isPigmentSurface(layer);
  for (let j = 0; j < 3; j++) {
    const k = i + j * 6, o = j * ATTR;
    A[o] = vertices[k + 3]; A[o + 1] = vertices[k + 4]; A[o + 2] = vertices[k + 5];
    A[o + 3] = worn ? skin[s + 1 + j * 2] : 0; A[o + 4] = worn ? skin[s + 2 + j * 2] : 0;
  }
}
export const SKY_SCALE = .97 * FAR / 2350;
export const LOOK_FOV = 85, LOOK_LENS = 0.8;
// 🧩 A large still shape's pieces: for each CHUNK faces in a row, the ball round them (x, y, z, radius, in the shape's own metres). Made once the shape has been drawn three times with the same numbers (a sample of them, as resident.mjs reads one), and made again when they change.
const CHUNK = 32, PIECES = new WeakMap();
function piecesOf(v) {
  const n = v.length, step = Math.max(1, Math.floor(n / 61));
  let print = n | 0;
  for (let i = 0; i < n; i += step) print = Math.imul(print ^ (v[i] * 4096) | 0, 16777619);
  let rec = PIECES.get(v);
  if (!rec) { PIECES.set(v, rec = { print, still: 0, balls: null }); return null; }
  if (rec.print !== print) { rec.print = print; rec.still = 0; rec.balls = null; return null; }
  if (rec.balls) return rec.balls;
  if (++rec.still < 3) return null;
  const count = Math.ceil(n / (CHUNK * 18)), balls = rec.balls = new Float32Array(count * 4);
  for (let c = 0; c < count; c++) {
    const from = c * CHUNK * 18, to = Math.min(n, from + CHUNK * 18);
    let x0 = Infinity, y0 = Infinity, z0 = Infinity, x1 = -Infinity, y1 = -Infinity, z1 = -Infinity;
    for (let i = from; i < to; i += 6) {
      const x = v[i], y = v[i + 1], z = v[i + 2];
      if (x < x0) x0 = x; if (x > x1) x1 = x; if (y < y0) y0 = y; if (y > y1) y1 = y; if (z < z0) z0 = z; if (z > z1) z1 = z;
    }
    balls[c * 4] = (x0 + x1) / 2; balls[c * 4 + 1] = (y0 + y1) / 2; balls[c * 4 + 2] = (z0 + z1) / 2;
    balls[c * 4 + 3] = Math.hypot(x1 - x0, y1 - y0, z1 - z0) / 2 * 1.001;
  }
  return balls;
}

function outside(pieces, c, m, pr, scaleX, scaleY, shiftX, shiftY, near, eyes) {
  const px = pieces[c], py = pieces[c + 1], pz = pieces[c + 2], rr = pieces[c + 3] * pr;
  const vz = px * m[8] + py * m[9] + pz * m[10] + m[11];
  let out = vz + rr < near;
  if (!out) {
    const vx = (px * m[0] + py * m[1] + pz * m[2] + m[3]) * scaleX + shiftX * vz, vy = (px * m[4] + py * m[5] + pz * m[6] + m[7]) * scaleY + shiftY * vz;
    const dx = Math.abs(vx) - vz, dy = Math.abs(vy) - vz, nx = 1 - (vx < 0 ? -shiftX : shiftX), ny = 1 - (vy < 0 ? -shiftY : shiftY);
    const r = eyes ? rr + eyes.gap + eyes.turn*(vz+rr) : rr;
    out = (dx > 0 && dx * dx > r * r * (scaleX * scaleX + nx * nx)) || (dy > 0 && dy * dy > r * r * (scaleY * scaleY + ny * ny)); // (unseen's own test, a piece at a time)
  }
  return out;
}

// On the card, skip only the largest hidden run. At most one extra
// draw and no change to the mesh, instance, skin, or triangle order.
const MIN_SKIP = 512;
function trimArena(resident, pieces, m, scale, sx, sy, ox, oy, eyes) {
  let start = 0, skip = 0, count = 0;
  for (let c = 0; c <= pieces.length; c += 4) {
    if (c < pieces.length && outside(pieces, c, m, scale, sx, sy, ox, oy, NEAR, eyes)) continue;
    if (c - start > count) { skip = start; count = c - start; }
    start = c + 4;
  }
  if (count / 4 * CHUNK >= MIN_SKIP) resident.skip(skip / 4 * CHUNK, count / 4 * CHUNK);
}

export class Projector {
  constructor(scene) {
    this.scene = scene;
    this.input = new Float64Array(12);
    this.modelToView = new Float64Array(12);
    this.clipped = new Float64Array(15);
    this.cutout = new Float64Array(12);
    this.attr = new Float32Array(ATTR * POOL); // the corners' records (ATTR)
    this.top = 0; // the next free record
    this.clipAttr = new Int32Array(5); // the records of the corners `draw` clips to
    this.cutAttr = new Int32Array(4); // and of those `put` cuts to
    this.layer = -1; // 🖼️ the texture layer the triangle at hand wears (-1: none)
    // 🪞 A shape drawn as in a mirror standing square to x or z: `{ ox, oz, sx, sz }` puts a point (x, z) of the world at
    // (ox + sx·x, oz + sz·z), turned over where sx or sz is -1; and `dim` darkens its colours, as a bounce does. (No backs are culled, so a turned-over shape needs nothing else. The card's resident shapes know neither: the view sets `resident` aside while it draws through a mirror.)
    this.reflect = null;
    this.dim = 1;
    this.lift = 0; // 📺 added to a screen's green, so the lens knows its pixels
    this.textures = null; // resolves a skin's texture key to a layer (textures.mjs), or null: no texturing
    this.bends = true; // (false while the sky is drawn: it is not wrapped round the ball)
    this.ground = 0; // the height the land lies at, in the room's own metres
    this.range = depthRange(0);
    this.nearest = 0;
  }
  // Once a frame, when the eye, the lens and the planet are set and before
  // anything is drawn. Depth is shared out by how near the nearest thing of
  // any size was last frame (planet.mjs); a frame that showed none keeps
  // what it had.
  frame() {
    this.poolSheet = null;
    this.stereoPortal = null;
    if (this.nearest < Infinity) this.range = depthRange(this.nearest);
    this.nearest = Infinity;
    this.horizon = this.planet ? sight(this.planet, this.eye.y - this.ground) : Infinity;
  }
  // The widest angle off straight ahead still in the picture, kept until the picture changes.
  wide() {
    const wider = this.card ? this.stretch || 1 : 1; // (the flat picture drawn for the card's lens reaches farther out)
    const reach = Math.hypot((1 + Math.abs(this.shiftX || 0)) / (this.sx * wider), (1 + Math.abs(this.shiftY || 0)) / (this.sy * wider)), lens = this.card ? 0 : this.lens || 0;
    if (this.wideFor !== reach || this.wideLens !== lens) { this.wideFor = reach; this.wideLens = lens; this.widest = widest(reach, lens); }
    return this.widest;
  }
  // Reject a shape only if it misses both cones. The extra angular
  // margin grows with depth, the distance to each pupil is constant.
  setEyeCones(cones) {
    this.eyeBounds = cones && {
      gap: Math.abs(cones[0][0]),
      turn: Math.max(...cones.map(([x,inv,yaw,pitch]) => Math.hypot(x*inv-yaw,pitch))),
      scale: Math.max(this.sx,this.sy)*(this.card ? this.stretch || 1 : 1),
    };
  }
  eyeEdge(depth) {
    const e = this.eyeBounds;
    return e ? 1+e.scale*(e.gap/depth+e.turn) : 1;
  }
  // Is all of this model out of the picture: over the horizon, past the far
  // side of the ball, or off to one side of where the eye looks? (By the
  // ball round its corners, before any corner is worked on.)
  unseen(vertices, x, y, z, yaw, pitch, scale, roll) {
    const b = ballOf(vertices), e = this.eye, f = this.forward;
    const lx = b.x * scale, ly = b.y * scale, lz = b.z * scale;
    const cr = Math.cos(roll), sr = Math.sin(roll), cp = Math.cos(pitch), sp = Math.sin(pitch), cy = Math.cos(yaw), sy = Math.sin(yaw);
    const rx = lx * cr - ly * sr, ry = lx * sr + ly * cr, py = ry * cp - lz * sp, pz = ry * sp + lz * cp;
    const M = this.reflect, ox = rx * cy + pz * sy, oz = -rx * sy + pz * cy;
    let wx = (M ? M.ox + M.sx * (ox + x) : ox + x) - e.x, wy = py + y - e.y, wz = (M ? M.oz + M.sz * (oz + z) : oz + z) - e.z, r = b.r * Math.abs(scale);
    if (this.planet && this.bends) {
      const R = this.planet, E = e.y - this.ground, up = wy + E;
      // 🕳️ From inside the planet nothing that stands wholly over the land is seen: the land is in the way.
      if (E < 0 && !pitch && !roll && y + b.low * scale - this.ground > 0.05 && scale > 0) return true;
      if (this.horizon < Infinity && hidden(R, E, Math.hypot(wx, wz), up, r)) return true; // (the view puts the horizon off at infinity for the shadows' solids: one is counted where it lies behind the land too)
      [wx, wy, wz] = bend(wx, up, wz, R, E);
      if (up + r > 0) r *= 1 + (up + r) / R; // (the ball spreads what stands high on it)
    }
    if ((!this.planet || !this.bends) && (this.card || !this.lens) && !this.warpStrength) {
      // A sphere outside any plane of the flat camera can be skipped before
      // touching its triangles. This matters for each narrow split viewport.
      const z = wx * f[0] + wy * f[1] + wz * f[2];
      if (z + r < NEAR) return true;
      if (this.eyeBounds) r += this.eyeBounds.gap + this.eyeBounds.turn*(z+r);
      const right = this.right, up = this.up, stretch = this.card ? this.stretch || 1 : 1;
      const sx = this.sx * stretch, sy = this.sy * stretch;
      const ox = this.shiftX || 0, oy = this.shiftY || 0;
      const x = (wx * right[0] + wy * right[1] + wz * right[2]) * sx + ox * z;
      const y = (wx * up[0] + wy * up[1] + wz * up[2]) * sy + oy * z;
      // Squared plane distance avoids normalizing the four planes per mesh.
      const dx = Math.abs(x) - z, dy = Math.abs(y) - z;
      const nx = 1 - (x < 0 ? -ox : ox), ny = 1 - (y < 0 ? -oy : oy);
      return (dx > 0 && dx * dx > r * r * (sx * sx + nx * nx)) ||
        (dy > 0 && dy * dy > r * r * (sy * sy + ny * ny));
    }
    const far = Math.hypot(wx, wy, wz);
    if (this.eyeBounds) r += this.eyeBounds.gap + this.eyeBounds.turn*(far+r);
    if (far <= r) return false;
    const a = this.wide() + Math.asin(r / far);
    return a < Math.PI && (wx * f[0] + wy * f[1] + wz * f[2]) / far < Math.cos(a);
  }
  // The planes of `unseen` for one point with some room about it, asked before
  // a mote or a flake is made at all. Null where the picture isn't flat.
  misses() {
    if ((this.planet && this.bends) || (!this.card && this.lens) || this.warpStrength || this.reflect || this.immersive) return null;
    const { x: ex, y: ey, z: ez } = this.eye, [fx, fy, fz] = this.forward, [rx, ry, rz] = this.right, [ux, uy, uz] = this.up;
    const stretch = this.card ? this.stretch || 1 : 1, sx = this.sx * stretch, sy = this.sy * stretch, ox = this.shiftX || 0, oy = this.shiftY || 0;
    const wide = Math.hypot(sx, 1 + Math.abs(ox)), tall = Math.hypot(sy, 1 + Math.abs(oy)), eyes = this.eyeBounds;
    return (px, py, pz, r) => {
      const x = px - ex, y = py - ey, z = pz - ez, ahead = x * fx + y * fy + z * fz;
      if (ahead + r < NEAR) return true;
      if (eyes) r += eyes.gap + eyes.turn * (ahead + r);
      return Math.abs((x * rx + y * ry + z * rz) * sx + ox * ahead) - ahead > r * wide ||
        Math.abs((x * ux + y * uy + z * uz) * sy + oy * ahead) - ahead > r * tall;
    };
  }
  // A screen-space mesh is contiguous in the scene. Keep its range so the
  // lens can submit it in one HUD pass, even when more world geometry follows.
  markOverlay(first) {
    const runs = this.hudRuns, end = this.scene.triangleCount;
    if (!runs || first === end) return;
    for (let z = first * 18 + 2; z < end * 18; z += 6) {
      if (!(this.scene.vertices[z] < -0.5)) {
        this.hudRuns = null; // Preserve per-vertex shader clipping for a mesh crossing the boundary.
        return;
      }
    }
    if (runs.length && runs[runs.length - 1] === first) runs[runs.length - 1] = end;
    else runs.push(first, end);
  }
  overlay(vertices, width, height, translucent = false, opacity = 1, textTheme = null) {
    if (this.immersive || this.worldOnly) return;
    const scene = this.scene, out = scene.vertices;
    const count = Math.min(Math.floor(vertices.length / 18), scene.maxTriangles - scene.triangleCount);
    if (count <= 0) return;
    if (opacity < 1/16) return;
    const first = scene.triangleCount;
    let at = first * 18;
    scene.triangleCount += count;
    const sx = -2 / width, sy = 2 / height, under = this.under || 0, tint = opacity < 1
      ? 2 * (1 + Math.max(1, Math.round(opacity * 8)))
      : translucent ? 2 : 0;
    for (let k = 0; k < count * 18; k += 6) {
      out[at++] = vertices[k] * sx;
      out[at++] = vertices[k + 1] * sy;
      out[at++] = 0.00001 + vertices[k + 2] - under;
      if (textTheme) {
        const r = vertices[k+3], mark = 2*Math.floor(r*.5+.25);
        const foreground = Math.max(r-mark,vertices[k+4],vertices[k+5]) >= .38;
        const ink = foreground === (textTheme === 'dark') ? .985 : .045;
        out[at++] = ink + mark + tint;
        out[at++] = ink;
        out[at++] = ink;
        continue;
      }
      out[at++] = vertices[k + 3] + tint;
      out[at++] = vertices[k + 4];
      out[at++] = vertices[k + 5];
    }
    this.markOverlay(first);
  }
  camera(eye, target, aspect, roll = 0, shortFov, viewUp) {
    this.eyeBounds = null;
    this.eye = eye;
    let x = target.x - eye.x,
      y = target.y - eye.y,
      z = target.z - eye.z;
    const length = Math.hypot(x, y, z);
    x /= length;
    y /= length;
    z /= length;
    const horizontal = Math.hypot(x, z) || 1;
    this.forward = [x, y, z];
    this.right = [-z / horizontal, 0, x / horizontal];
    this.up = [(-x * y) / horizontal, horizontal, (-z * y) / horizontal];
    // A replay may look straight up or be inverted. Rebuild an orthogonal
    // frame after interpolating the recorded forward and up vectors.
    if (viewUp) {
      const [u,v,w] = viewUp;
      const rx = y*w-z*v, ry = z*u-x*w, rz = x*v-y*u;
      const size = Math.hypot(rx,ry,rz);
      if (size > 1e-8) {
        this.right = [rx/size,ry/size,rz/size];
        this.up = [(ry*z-rz*y)/size,(rz*x-rx*z)/size,(rx*y-ry*x)/size];
      }
    }
    if (roll) {
      // A tilt of the head: right and up turn together about the forward axis.
      const c = Math.cos(roll), s = Math.sin(roll), r = this.right, u = this.up;
      this.right = [r[0] * c + u[0] * s, r[1] * c + u[1] * s, r[2] * c + u[2] * s];
      this.up = [u[0] * c - r[0] * s, u[1] * c - r[1] * s, u[2] * c - r[2] * s];
    }
    // Free look fits its reference field on the shorter screen axis.
    const tan = shortFov !== undefined ? Math.tan(shortFov * Math.PI / 360) / Math.min(1, aspect) : aspect < 1 ? Math.min(Math.sqrt(3), 1 / aspect) : 1;
    this.sx = 1 / (tan * aspect);
    this.sy = 1 / tan;
  }
  replayCamera(shot, aspect, zoom, gpu) {
    const look = shot.look;
    this.camera(shot.eye, shot.aim, aspect, 0, LOOK_FOV, shot.up);
    const scale = (look?.scale ?? Math.max(this.sx, this.sy)) * zoom / Math.max(this.sx, this.sy);
    this.sx *= scale;
    this.sy *= scale;
    this.lens = look?.bend ?? LOOK_LENS;
    this.card = gpu;
    this.stretch = gpu ? lensWide(this.sx, this.sy, this.lens) : 1;
    this.halvings = 3;
    if (!gpu) this.nearest = 0; // The software post pass reconstructs distance from this single depth range.
    this.frame();
    return { ...look, ...projectRadio(this, look?.radio), sx: this.sx, sy: this.sy, wide: this.stretch, lens: this.lens,
      focus: look?.focus ?? 8, dof: look?.dof ?? 1, range: this.range, aa: 2 };
  }
  replaySky(layers, pose) {
    if (!layers) return;
    const { eye, scene } = this;
    for (const [index, mesh] of layers.entries()) {
      const first = scene.triangleCount;
      this.draw(mesh, eye.x, eye.y, eye.z, pose?.yaw ?? 0, pose?.pitch ?? 0, SKY_SCALE, pose?.roll ?? 0);
      const depth = this.immersive ? -(index+1) : 1 - (index+1) / 0x400000;
      for (let i = first * 18 + 2; i < scene.triangleCount * 18; i += 6) scene.vertices[i] = depth;
      if (scene.uvs) for (let i = first * 12 + 2; i < scene.triangleCount * 12; i += 4) scene.uvs[i] = 0;
    }
  }
  // The video-card hosts cut only the covered fragments inside a tapered
  // capsule. The two ends carry their projected centre, radius and depth.
  // Legacy triangle sinks use the shortened sight lines below.
  look(points = null, short = .45) {
    this.aperture = null;
    if (!points?.length) return (this.cut = null);
    const e = this.eye, [r, u, f] = [this.right, this.up, this.forward];
    this.cut = [];
    const ends = [];
    for (const [i,p] of points.entries()) {
      const dx = p.x-e.x, dy = p.y-e.y, dz = p.z-e.z, distance = Math.hypot(dx,dy,dz);
      if (distance <= short) continue;
      const x = dx*r[0]+dy*r[1]+dz*r[2], y = dx*u[0]+dy*u[1]+dz*u[2], z = dx*f[0]+dy*f[1]+dz*f[2];
      const k = (distance-short)/distance;
      this.cut.push(x*k,y*k,z*k);
      if ((i === 0 || i === 2) && z*k > NEAR) {
        const radius = 1.5 * (points.length === 1 ? .46 : i === 0 ? .29 : .23); // (half as wide again, 2026-12-10, @jeffrey: "make the iris wider")
        ends.push([x/z,y/z,Math.min(.55,radius/z),1/(z*k)]);
      }
    }
    if (!this.cut.length) this.cut = null;
    if (ends.length) this.aperture = [...ends[0], ...(ends[1] || ends[0])];
  }

  // NDC before foveation and lens distortion -> camera-space tangent.
  // Read after zoom, camera offset and projection stretch have settled.
  portalUniforms() {
    if (!(this.card || this.scene.fragmentPortal) || !this.cut || !this.aperture) return null;
    const stretch = this.card ? this.stretch || 1 : 1;
    const rx = 1 / (this.sx * stretch), ry = 1 / (this.sy * stretch);
    return [...this.aperture, rx,ry,-(this.shiftX || 0)*rx,-(this.shiftY || 0)*ry];
  }
  // Does this face (three points in view space, flat in `a`) cross a sight line?
  veils(a) {
    const e1x = a[3] - a[0], e1y = a[4] - a[1], e1z = a[5] - a[2],
      e2x = a[6] - a[0], e2y = a[7] - a[1], e2z = a[8] - a[2];
    for (let i = 0; i < this.cut.length; i += 3) {
      const dx = this.cut[i], dy = this.cut[i + 1], dz = this.cut[i + 2];
      // Möller–Trumbore from the eye (the origin of view space) along d.
      const px = dy * e2z - dz * e2y, py = dz * e2x - dx * e2z, pz = dx * e2y - dy * e2x;
      const det = e1x * px + e1y * py + e1z * pz;
      if (det > -1e-9 && det < 1e-9) continue;
      const inv = 1 / det, tx = -a[0], ty = -a[1], tz = -a[2];
      const s = (tx * px + ty * py + tz * pz) * inv;
      if (s < 0 || s > 1) continue;
      const qx = ty * e1z - tz * e1y, qy = tz * e1x - tx * e1z, qz = tx * e1y - ty * e1x;
      const v = (dx * qx + dy * qy + dz * qz) * inv;
      if (v < 0 || s + v > 1) continue;
      const t = (e2x * qx + e2y * qy + e2z * qz) * inv;
      if (t > 0 && t < 1) return true;
    }
    return false;
  }
  // A world point to screen space: x right and y up in -1..1, or null behind.
  project(x, y, z, near = 0.1) {
    const e = this.eye,
      dx = x - e.x,
      dy = y - e.y,
      dz = z - e.z;
    const [r, u, f] = [this.right, this.up, this.forward];
    // (On the planet: round the ball, as the shapes are.)
    let wx = dx, wy = dy, wz = dz;
    if (this.planet) [wx, wy, wz] = bend(dx, y - this.ground, dz, this.planet, e.y - this.ground);
    const depth = wx * f[0] + wy * f[1] + wz * f[2];
    if (depth < near) return null;
    const px = (wx * r[0] + wy * r[1] + wz * r[2]) / depth, py = (wx * u[0] + wy * u[1] + wz * u[2]) / depth, k = this.squeeze(px, py);
    return { x: px * k * this.sx + (this.shiftX || 0), y: py * k * this.sy + (this.shiftY || 0), depth };
  }
  // 🔭 The lens (0: none, a flat picture as a pinhole makes it; 1: all of
  // it). A flat picture of a wide view stretches whatever is near its edges.
  // The lens keeps the middle exactly as the flat picture has it and draws
  // the edges in toward it, as a wide lens does (the stereographic one: a
  // thing at angle a from the middle lies 2 tan(a/2) out, not tan(a)), so
  // the same screen holds more of the world to either side and nothing at
  // the edge is pulled long. How much a point at (x, y) over its depth moves in:
  // 🔭 When the card bends the finished picture (lens-host.mjs) no corner is moved here.
  bend(x, y) {
    return this.card ? 1 : this.squeeze(x, y);
  }
  squeeze(x, y) {
    return lensScale(x, y, this.lens);
  }
  // One triangle, in the eye's own space (right, up, ahead), put on the
  // screen in its colour. Under the lens a straight edge is a curve, so an
  // edge that is long on the screen is halved, and its halves again (to
  // `depth` times): by the edge alone, so two triangles that share one
  // halve it at the same place and no gap opens between them.
  // A new corner record, `t` of the way from record a to record b (a, when the pool is spent).
  mix(a, b, t) {
    const top = this.top, A = this.attr;
    if (top + ATTR > A.length) return a;
    for (let i = 0; i < ATTR; i++) A[top + i] = A[a + i] + (A[b + i] - A[a + i]) * t;
    this.top = top + ATTR;
    return top;
  }
  put(x0, y0, z0, x1, y1, z1, x2, y2, z2, k0, k1, k2, depth) {
    // (On the card the picture is drawn flat and wider, to be bent after: card, stretch.)
    const near = NEAR, sx = this.sx * (this.card ? this.stretch || 1 : 1), sy = this.sy * (this.card ? this.stretch || 1 : 1), ox = this.shiftX || 0, oy = this.shiftY || 0;
    // 🌍 The land is a small planet's, wrapped round a ball of radius
    // `planet`: a thing a way off along the ground stands that far round the
    // ball, upright on it (so a tower far off leans away), and what is
    // farther than half way round is at the far side. The sky, which is
    // drawn far off about the eye, is left where it is (`bends` is off for
    // it). (The corners passed on to the halves are the flat ones: each is
    // bent here.)
    const fx0 = x0, fy0 = y0, fz0 = z0, fx1 = x1, fy1 = y1, fz1 = z1, fx2 = x2, fy2 = y2, fz2 = z2;
    let bow = 0, r0 = 0, r1 = 0, r2 = 0; // (each corner's own distance from the ball's middle)
    let flat = 0, g0 = 0, g1 = 0, g2 = 0; // lying on the land: how far the eye stands off the land at each corner
    let d0 = 0, d1 = 0, d2 = 0; // how much nearer each corner is written than it is (a share of its distance)
    let w0 = false, w1 = false, w2 = false; // edges that run too far round the ball to be judged by their ends
    if (this.planet && this.bends) {
      const R = this.planet, E = this.eye.y - this.ground, ux = this.right[1], uy = this.up[1], uz = this.forward[1];
      let gone = 0; // corners past the far side of the ball: a shape that is all there is not drawn
      let nearby = Infinity, reach = 0, top = -Infinity, low = Infinity; // the corners least and most far off along the ground, the highest and the lowest
      for (let c = 0; c < 3; c++) {
        const x = c === 0 ? x0 : c === 1 ? x1 : x2, y = c === 0 ? y0 : c === 1 ? y1 : y2, z = c === 0 ? z0 : c === 1 ? z1 : z2;
        const h = x * ux + y * uy + z * uz, d = Math.sqrt(Math.max(0, x * x + y * y + z * z - h * h));
        if (d > Math.PI * R) gone++;
        if (d < nearby) nearby = d;
        if (d > reach) reach = d;
        if (h + E > top) top = h + E;
        if (h + E < low) low = h + E;
        const turn = Math.min(Math.PI, d / R), out = R + h + E;
        const along = d > 1e-6 ? (out * Math.sin(turn)) / d : out / R, lift = out * Math.cos(turn) - R - E;
        // (Across the ground: scaled; up: where the ball puts it.)
        const nx = (x - h * ux) * along + ux * lift, ny = (y - h * uy) * along + uy * lift, nz = (z - h * uz) * along + uz * lift;
        if (c === 0) { x0 = nx; y0 = ny; z0 = nz; r0 = out; } else if (c === 1) { x1 = nx; y1 = ny; z1 = nz; r1 = out; } else { x2 = nx; y2 = ny; z2 = nz; r2 = out; }
      }
      // 🌄 Every corner over the horizon, or past the far side: is all of it?
      // (By the circle round it on the ground: a big shape, a great square
      // of the far land, may still reach back over to the eye.)
      if (gone === 3 || nearby > this.horizon) {
        const mx = (fx0 + fx1 + fx2) / 3, my = (fy0 + fy1 + fy2) / 3, mz = (fz0 + fz1 + fz2) / 3, mh = mx * ux + my * uy + mz * uz;
        let wide = 0;
        for (let c = 0; c < 3; c++) {
          const vx = (c === 0 ? fx0 : c === 1 ? fx1 : fx2) - mx, vy = (c === 0 ? fy0 : c === 1 ? fy1 : fy2) - my, vz = (c === 0 ? fz0 : c === 1 ? fz1 : fz2) - mz, vh = vx * ux + vy * uy + vz * uz;
          wide = Math.max(wide, vx * vx + vy * vy + vz * vz - vh * vh);
        }
        const off = Math.sqrt(Math.max(0, mx * mx + my * my + mz * mz - mh * mh)) - Math.sqrt(wide);
        if (off > Math.min(Math.PI * R, this.horizon < Infinity ? this.horizon + (top > 0 ? Math.sqrt(2 * top * R) : 0) : Infinity)) return;
      }
      // 🪢 An edge that runs a long way round the ball (over half its radius)
      // is not to be judged by its two ends: both may be out of the picture,
      // or behind the eye, with its middle in plain sight. It is halved first.
      if (reach > R / 4 && depth > 0) {
        const most = (R * R) / 4;
        w0 = (fx0 - fx1) * (fx0 - fx1) + (fy0 - fy1) * (fy0 - fy1) + (fz0 - fz1) * (fz0 - fz1) - (r0 - r1) * (r0 - r1) > most;
        w1 = (fx1 - fx2) * (fx1 - fx2) + (fy1 - fy2) * (fy1 - fy2) + (fz1 - fz2) * (fz1 - fz2) - (r1 - r2) * (r1 - r2) > most;
        w2 = (fx2 - fx0) * (fx2 - fx0) + (fy2 - fy0) * (fy2 - fy0) + (fz2 - fz0) * (fz2 - fz0) - (r2 - r0) * (r2 - r0) > most;
      }
      bow = (8 * R * BOW) / sy;
      // 🧻 (Few shapes have a corner in the thin layer on the land: only they pay for it.)
      if (low < 0.04 && top > -LAYER) {
        d0 = layerBias(r0 - R); d1 = layerBias(r1 - R); d2 = layerBias(r2 - R);
        if (top <= LAYER && low >= -LAYER) {
          // How far the eye stands off the land at each corner (off the flat that touches the ball there).
          const C = R + E;
          flat = 8 * R * THIN;
          g0 = Math.abs(x0 * x0 + y0 * y0 + z0 * z0 + C * (x0 * ux + y0 * uy + z0 * uz)) / r0;
          g1 = Math.abs(x1 * x1 + y1 * y1 + z1 * z1 + C * (x1 * ux + y1 * uy + z1 * uz)) / r1;
          g2 = Math.abs(x2 * x2 + y2 * y2 + z2 * z2 + C * (x2 * ux + y2 * uy + z2 * uz)) / r2;
        }
      }
    }
    // 🔪 A corner behind the eye (the ball can put one there; inside the
    // ball `draw` leaves every such cut to here, after the bending): what is
    // ahead of the near plane is kept, as three corners or four.
    const b0 = z0 < near, b1 = z1 < near, b2 = z2 < near, behind = b0 || b1 || b2, q = this.cutout, wide = w0 || w1 || w2;
    let ax = 0, ay = 0, bx = 0, by = 0, cx = 0, cy = 0, kept = 3;
    if (!behind) {
      const k0 = this.bend(x0 / z0, y0 / z0), k1 = this.bend(x1 / z1, y1 / z1), k2 = this.bend(x2 / z2, y2 / z2);
      ax = (x0 * k0 * sx) / z0 + ox; ay = (y0 * k0 * sy) / z0 + oy; bx = (x1 * k1 * sx) / z1 + ox; by = (y1 * k1 * sy) / z1 + oy;
      cx = (x2 * k2 * sx) / z2 + ox; cy = (y2 * k2 * sy) / z2 + oy;
      // Wholly off one side of the picture: not drawn.
      const edge = this.eyeBounds ? this.eyeEdge(Math.min(z0,z1,z2)) : 1;
      if (!wide && ((ax < -edge && bx < -edge && cx < -edge) || (ax > edge && bx > edge && cx > edge) ||
          (ay < -edge && by < -edge && cy < -edge) || (ay > edge && by > edge && cy > edge))) return;
    } else {
      if (!wide && b0 && b1 && b2) return;
      if (!b0) { const k = this.bend(x0 / z0, y0 / z0); ax = (x0 * k * sx) / z0 + ox; ay = (y0 * k * sy) / z0 + oy; }
      if (!b1) { const k = this.bend(x1 / z1, y1 / z1); bx = (x1 * k * sx) / z1 + ox; by = (y1 * k * sy) / z1 + oy; }
      if (!b2) { const k = this.bend(x2 / z2, y2 / z2); cx = (x2 * k * sx) / z2 + ox; cy = (y2 * k * sy) / z2 + oy; }
      kept = 0;
      const qa = this.cutAttr;
      for (let j = 0; j < 3 && !wide; j++) {
        const x = j === 0 ? x0 : j === 1 ? x1 : x2, y = j === 0 ? y0 : j === 1 ? y1 : y2, z = j === 0 ? z0 : j === 1 ? z1 : z2;
        const px = j === 0 ? x2 : j === 1 ? x0 : x1, py = j === 0 ? y2 : j === 1 ? y0 : y1, pz = j === 0 ? z2 : j === 1 ? z0 : z1;
        const kc = j === 0 ? k0 : j === 1 ? k1 : k2, kp = j === 0 ? k2 : j === 1 ? k0 : k1;
        if (z >= near !== pz >= near) {
          const t = (near - pz) / (z - pz);
          qa[kept / 3] = this.mix(kp, kc, t);
          q[kept++] = px + (x - px) * t; q[kept++] = py + (y - py) * t; q[kept++] = near;
        }
        if (z >= near) { qa[kept / 3] = kc; q[kept++] = x; q[kept++] = y; q[kept++] = z; }
      }
      kept /= 3;
      let left = 0, right = 0, low = 0, high = 0;
      for (let j = 0; j < kept; j++) {
        const z = q[j * 3 + 2], k = this.bend(q[j * 3] / z, q[j * 3 + 1] / z);
        const px = (q[j * 3] = (q[j * 3] * k * sx) / z + ox), py = (q[j * 3 + 1] = (q[j * 3 + 1] * k * sy) / z + oy);
        const edge = this.eyeEdge(z);
        if (px < -edge) left++; else if (px > edge) right++;
        if (py < -edge) low++; else if (py > edge) high++;
      }
      if (!wide && (left === kept || right === kept || low === kept || high === kept)) return;
    }
    if (depth > 0) {
      // An edge is halved when it is long in the picture, when it would cut
      // too far under the ball's round (by how far its ends are apart round
      // the ball, and how near the nearer is), and when it passes behind the
      // eye: each by the edge alone, so both shapes on it halve it alike.
      const fine = this.fine || 0.12, LONG = fine * fine; // (0.12 is a sixteenth of the picture's width: short enough that two flat things a few millimetres apart keep their order)
      let e0 = w0 || b0 !== b1, e1 = w1 || b1 !== b2, e2 = w2 || b2 !== b0;
      if (!e0 && !b0) {
        const u = ax - bx, v = ay - by;
        if (u * u + v * v > LONG) e0 = true;
        else if (bow > 0) { const p = x0 - x1, s = y0 - y1, t = z0 - z1, o = r0 - r1, z = z0 < z1 ? z0 : z1; e0 = p * p + s * s + t * t - o * o > (flat ? flat * Math.max(g0 < g1 ? g0 : g1, 0.03 * z) : bow * z); }
      }
      if (!e1 && !b1) {
        const u = bx - cx, v = by - cy;
        if (u * u + v * v > LONG) e1 = true;
        else if (bow > 0) { const p = x1 - x2, s = y1 - y2, t = z1 - z2, o = r1 - r2, z = z1 < z2 ? z1 : z2; e1 = p * p + s * s + t * t - o * o > (flat ? flat * Math.max(g1 < g2 ? g1 : g2, 0.03 * z) : bow * z); }
      }
      if (!e2 && !b2) {
        const u = cx - ax, v = cy - ay;
        if (u * u + v * v > LONG) e2 = true;
        else if (bow > 0) { const p = x2 - x0, s = y2 - y0, t = z2 - z0, o = r2 - r0, z = z2 < z0 ? z2 : z0; e2 = p * p + s * s + t * t - o * o > (flat ? flat * Math.max(g2 < g0 ? g2 : g0, 0.03 * z) : bow * z); }
      }
      if (e0 || e1 || e2) {
        x0 = fx0; y0 = fy0; z0 = fz0; x1 = fx1; y1 = fy1; z1 = fz1; x2 = fx2; y2 = fy2; z2 = fz2;
        const mx0 = (x0 + x1) / 2, my0 = (y0 + y1) / 2, mz0 = (z0 + z1) / 2, mx1 = (x1 + x2) / 2, my1 = (y1 + y2) / 2, mz1 = (z1 + z2) / 2,
          mx2 = (x2 + x0) / 2, my2 = (y2 + y0) / 2, mz2 = (z2 + z0) / 2, d = depth - 1;
        const m0 = this.mix(k0, k1, 0.5), m1 = this.mix(k1, k2, 0.5), m2 = this.mix(k2, k0, 0.5);
        if (e0 && e1 && e2) {
          this.put(x0, y0, z0, mx0, my0, mz0, mx2, my2, mz2, k0, m0, m2, d);
          this.put(mx0, my0, mz0, x1, y1, z1, mx1, my1, mz1, m0, k1, m1, d);
          this.put(mx2, my2, mz2, mx1, my1, mz1, x2, y2, z2, m2, m1, k2, d);
          this.put(mx0, my0, mz0, mx1, my1, mz1, mx2, my2, mz2, m0, m1, m2, d);
        } else if (e0 && e1) {
          this.put(mx0, my0, mz0, x1, y1, z1, mx1, my1, mz1, m0, k1, m1, d);
          this.put(x0, y0, z0, mx0, my0, mz0, mx1, my1, mz1, k0, m0, m1, d);
          this.put(x0, y0, z0, mx1, my1, mz1, x2, y2, z2, k0, m1, k2, d);
        } else if (e1 && e2) {
          this.put(mx1, my1, mz1, x2, y2, z2, mx2, my2, mz2, m1, k2, m2, d);
          this.put(x1, y1, z1, mx1, my1, mz1, mx2, my2, mz2, k1, m1, m2, d);
          this.put(x1, y1, z1, mx2, my2, mz2, x0, y0, z0, k1, m2, k0, d);
        } else if (e2 && e0) {
          this.put(mx2, my2, mz2, x0, y0, z0, mx0, my0, mz0, m2, k0, m0, d);
          this.put(x2, y2, z2, mx2, my2, mz2, mx0, my0, mz0, k2, m2, m0, d);
          this.put(x2, y2, z2, mx0, my0, mz0, x1, y1, z1, k2, m0, k1, d);
        } else if (e0) {
          this.put(x0, y0, z0, mx0, my0, mz0, x2, y2, z2, k0, m0, k2, d);
          this.put(mx0, my0, mz0, x1, y1, z1, x2, y2, z2, m0, k1, k2, d);
        } else if (e1) {
          this.put(x1, y1, z1, mx1, my1, mz1, x0, y0, z0, k1, m1, k0, d);
          this.put(mx1, my1, mz1, x2, y2, z2, x0, y0, z0, m1, k2, k0, d);
        } else {
          this.put(x2, y2, z2, mx2, my2, mz2, x1, y1, z1, k2, m2, k1, d);
          this.put(mx2, my2, mz2, x0, y0, z0, x1, y1, z1, m2, k0, k1, d);
        }
        return;
      }
    }
    let shade = 1; // (seen from orbit, the side away from the sun is darker)
    if (r0 && this.orbitLight) {
      const axis = this.orbitLight, center = 3 * (this.planet + this.eye.y - this.ground);
      const nx = x0 + x1 + x2 + center * this.right[1];
      const ny = y0 + y1 + y2 + center * this.up[1];
      const nz = z0 + z1 + z2 + center * this.forward[1];
      const diffuse = Math.max(0, (nx*axis[0] + ny*axis[1] + nz*axis[2]) / (r0 + r1 + r2));
      const light = 1 - this.orbitShade * (1 - diffuse);
      shade = light;
    }
    if (!behind) return this.emit(ax, ay, z0 * (1 - d0), bx, by, z1 * (1 - d1), cx, cy, z2 * (1 - d2), k0, k1, k2, shade);
    const qa = this.cutAttr;
    for (let j = 1; j + 1 < kept; j++) this.emit(q[0], q[1], q[2], q[j * 3], q[j * 3 + 1], q[j * 3 + 2], q[j * 3 + 3], q[j * 3 + 4], q[j * 3 + 5], qa[0], qa[j], qa[j + 1], shade);
  }
  // One triangle as it lies in the picture (x and y there, z how far ahead), written for the card.
  includeScreenPoint(x, y) {
    const bounds = this.screenBounds;
    bounds[0] = Math.min(bounds[0], x); bounds[1] = Math.min(bounds[1], y);
    bounds[2] = Math.max(bounds[2], x); bounds[3] = Math.max(bounds[3], y);
  }
  // Both the resident meshes and streamed triangles carry the same tags.
  // Bit 16 selects a Raxball ink, with bit 4 distinguishing the ball.
  get blueMark() {
    if (!this.marks) return 0;
    if (this.ringed === 'ball') return 20;
    if (this.ringed === 'rival') return 16;
    return (this.ringed ? 4 : 0) + (this.kept ? 2 : 0);
  }
  emit(ax, ay, z0, bx, by, z1, cx, cy, z2, k0, k1, k2, shade = 1, A = this.attr, skin = null, s = 0) {
    // Over budget: drop the rest of this frame's geometry, never throw
    // (a throw here stops the frame loop and freezes the game).
    if (this.scene.triangleCount >= this.scene.maxTriangles) {
      this.overflow = true;
      return;
    }
    const v = this.scene.vertices, range = this.range, split = range.split, open = range.open;
    shade *= this.dim; // (🪞 a bounce's darkening)
    // Each corner's own colour (its record), lit as the shape is.
    let r0 = A[k0] * shade, g0 = A[k0 + 1] * shade, b0 = A[k0 + 2] * shade;
    let r1 = A[k1] * shade, g1 = A[k1 + 1] * shade, b1 = A[k1 + 2] * shade;
    let r2 = A[k2] * shade, g2 = A[k2 + 1] * shade, b2 = A[k2 + 2] * shade;
    // 📏 How near the nearest thing of any size is, past the eye's own few metres: the next frame's depth goes by it (`frame`).
    const least = z0 < z1 ? (z0 < z2 ? z0 : z2) : z1 < z2 ? z1 : z2;
    if (least < this.nearest && (z0 > SPLIT || z1 > SPLIT || z2 > SPLIT) && Math.abs((bx - ax) * (cy - ay) - (cx - ax) * (by - ay)) > SIZED)
      this.nearest = least > SPLIT ? least : SPLIT;
    // 📉 Coming apart (decay, 0 to 1, when the server has gone): the picture
    // goes to points. Each shape has its own number, and by it its turn
    // comes: then it is no longer a face but the points that lay on it, as
    // many as its room on the screen holds, each a small square whose size is
    // by how far off it is (near ones large, far ones a pixel), so the cloud
    // has the world's depth. The points wink, a few go a terminal's green,
    // and then they fall, each in its own time and the near ones fastest
    // across the screen, as near things do. (Until 2026-11-29 the shapes
    // stayed whole: they snapped to a coarse grid, slipped in bands and
    // dropped, which was large triangles everywhere.)
    if (this.decay > 0 && !this.dotting) {
      const g = this.decay, tick = Math.floor((this.decayAt || 0) / 110);
      let h = (Math.imul((ax * 4096) | 0, 73856093) ^ Math.imul((ay * 4096) | 0, 19349663) ^ Math.imul((z0 * 16) | 0, 83492791)) >>> 0;
      const roll = () => ((h = (Math.imul(h, 1664525) + 1013904223) >>> 0) / 4294967296);
      const area = Math.abs((bx - ax) * (cy - ay) - (cx - ax) * (by - ay)) / 2, zm = (z0 + z1 + z2) / 3;
      // A lost link should leave the room legible. Keep large faces as landmarks.
      if (roll() < g * .14 / (1 + area * 45)) {
        const wide = this.sy ? this.sx / this.sy : 1, focal = this.sy || 1.2;
        const dot = (z) => Math.max(0.0018, Math.min(0.012, 0.025 / Math.max(0.4, z))) * (1 - 0.4 * g);
        // (How far a point has fallen on the screen: slow gravity from its own moment, over its distance.)
        const fall = (own, z) => { const t = Math.max(0, g - 0.28 - 0.42 * own) * 1.5; return (1.6 * t * t * focal) / Math.max(0.5, z); };
        const room = this.scene.maxTriangles * 0.72 - this.scene.triangleCount;
        const s0 = dot(zm), small = area < 3 * s0 * s0;
        if (!small && room < 64) return; // (no room left this frame for its points: it is gone, never drawn whole)
        const n = small ? 0 : Math.min(28, room >> 1, Math.max(1, Math.round((area / (s0 * s0)) * 0.24 * (1 - 0.55 * g))));
        this.dotting = true;
        if (!n) {
          // (A shape already as small as a point is one: it winks and falls whole.)
          const own = roll(), d = fall(own, zm);
          if (((Math.imul(h ^ tick, 2654435761) >>> 0) % 1000) / 1000 >= g * 0.35) this.emit(ax, ay - d, z0, bx, by - d, z1, cx, cy - d, z2, k0, k1, k2, shade);
        } else for (let i = 0; i < n; i++) {
          let u = roll(), v = roll();
          if (u + v > 1) { u = 1 - u; v = 1 - v; }
          const w = 1 - u - v, z = z0 * w + z1 * u + z2 * v, own = roll();
          if (((Math.imul((h + i) ^ tick, 2654435761) >>> 0) % 1000) / 1000 < g * 0.22) continue; // a wink
          const sz = dot(z) * (0.6 + 0.8 * own), x = ax * w + bx * u + cx * v, y = ay * w + by * u + cy * v - fall(own, z), k = w > u && w > v ? k0 : u > v ? k1 : k2;
          const sxw = sz * wide;
          this.emit(x - sxw, y - sz, z, x + sxw, y - sz, z, x + sxw, y + sz, z, k, k, k, shade);
          this.emit(x - sxw, y - sz, z, x + sxw, y + sz, z, x - sxw, y + sz, z, k, k, k, shade);
        }
        this.dotting = false;
        return;
      }
    }
    // 🪡 A thing thinner than a pixel (a rail, a rung, a post far off) fell between the pixels' middles and was drawn in some and not others, so it broke up and crawled as the eye moved. Such a sliver is widened across its length to `thin.least` of the picture's pixels, about its own middle, so it stays one unbroken hard line; its corners keep their depths, colours and places on a texture. What is wide enough is not touched. (`thin`: view.mjs, from the size the card drew the world at last frame; the middle of the picture is drawn finer, so its pixels are smaller.)
    const thin = this.thin;
    if (thin) {
      const mx = (ax + bx + cx) / 3, my = (ay + by + cy) / 3;
      const middle = thin.fovea > 0 && Math.abs(mx - thin.cx) < thin.fovea && Math.abs(my - thin.cy) < thin.fovea;
      const px = middle ? thin.mx : thin.fx, py = middle ? thin.my : thin.fy, least = thin.least;
      // (In pixels, from the middle.)
      const x0 = (ax - mx) / px, y0 = (ay - my) / py, x1 = (bx - mx) / px, y1 = (by - my) / py, x2 = (cx - mx) / px, y2 = (cy - my) / py;
      const e01 = (x1 - x0) ** 2 + (y1 - y0) ** 2, e12 = (x2 - x1) ** 2 + (y2 - y1) ** 2, e20 = (x0 - x2) ** 2 + (y0 - y2) ** 2;
      const long = e01 > e12 ? (e01 > e20 ? e01 : e20) : e12 > e20 ? e12 : e20;
      const twice = Math.abs((x1 - x0) * (y2 - y0) - (x2 - x0) * (y1 - y0)); // the width across the longest edge is twice / its length
      // (Only a face turned to the eye: one seen edge on, as a box's side beside its front or the land at the horizon, is thin for how it lies, not for how small it is, and widened it fought the face beside it for the same pixels.)
      let facing = false;
      if (long > least * least && twice * twice < least * least * long && twice > 1e-9 * long) {
        const wide = this.card ? this.stretch || 1 : 1, kx = 1 / (this.sx * wide), ky = 1 / (this.sy * wide), ox = this.shiftX || 0, oy = this.shiftY || 0;
        const X0 = (ax - ox) * kx * z0, Y0 = (ay - oy) * ky * z0, X1 = (bx - ox) * kx * z1, Y1 = (by - oy) * ky * z1, X2 = (cx - ox) * kx * z2, Y2 = (cy - oy) * ky * z2;
        const ux = X1 - X0, uy = Y1 - Y0, uz = z1 - z0, vx = X2 - X0, vy = Y2 - Y0, vz = z2 - z0;
        const nx = uy * vz - uz * vy, ny = uz * vx - ux * vz, nz = ux * vy - uy * vx;
        const sx = X0 + X1 + X2, sy = Y0 + Y1 + Y2, sz = z0 + z1 + z2, along = nx * sx + ny * sy + nz * sz;
        facing = along * along > thin.facing * thin.facing * (nx * nx + ny * ny + nz * nz) * (sx * sx + sy * sy + sz * sz);
      }
      if (facing) {
        const length = Math.sqrt(long);
        const ex = (long === e01 ? x1 - x0 : long === e12 ? x2 - x1 : x0 - x2) / length, ey = (long === e01 ? y1 - y0 : long === e12 ? y2 - y1 : y0 - y2) / length;
        const grow = (least * length) / twice - 1; // each corner's offset across the line, from the middle, is this much more
        const d0 = (y0 * ex - x0 * ey) * grow, d1 = (y1 * ex - x1 * ey) * grow, d2 = (y2 * ex - x2 * ey) * grow;
        ax -= ey * d0 * px; ay += ex * d0 * py;
        bx -= ey * d1 * px; by += ex * d1 * py;
        cx -= ey * d2 * px; cy += ex * d2 * py;
      }
    }
    // Depth (planet.mjs depthAt): all one part, or the eye's own few metres and then the far.
    const a = range.a, b = range.b;
    let d0, d1, d2;
    if (this.immersive) { d0 = z0; d1 = z1; d2 = z2; }
    else if (split === Infinity) { d0 = a - b / z0; d1 = a - b / z1; d2 = a - b / z2; }
    else {
      const c = range.c, d = range.d;
      d0 = z0 <= split ? a - b / z0 : z0 >= open ? c - d / z0 : SHARE;
      d1 = z1 <= split ? a - b / z1 : z1 >= open ? c - d / z1 : SHARE;
      d2 = z2 <= split ? a - b / z2 : z2 >= open ? c - d / z2 : SHARE;
    }
    // 📺 A screen's green is lifted (lens-host.mjs); 🖼️ a textured shape's
    // blue is lifted by 8, and its corners' places on the texture go to the
    // second buffer, over their distance, so the card can undo the
    // perspective (u/z, v/z, 1/z, layer).
    // ✏️ A shape the lens rings (its outline, drawn in the picture round what is seen of it) has its blue lifted by 4 under the texture's 8.
    // Stereo shares this stream between both eyes. It has no separate UV
    // buffer, so pass the flagstone's constant cell number in the blue mark.
    const lift = this.lift, tex = this.layer >= 0 && (!this.immersive || this.layer === this.walkLayer) ? 8 : 0;
    let blue = tex + this.blueMark;
    if (this.immersive && this.layer>=0 && this.layer===this.flagstoneLayer) {
      const band=Math.round((skin ? skin[s+2] : A[k0+4])/32);
      if (band) blue=16 + 2*(2*Math.abs(band)-(band<0?1:2));
    }
    if ((lift & 4) && this.screenBounds) {
      this.includeScreenPoint(ax, ay); this.includeScreenPoint(bx, by); this.includeScreenPoint(cx, cy);
    }
    const tri = this.scene.triangleCount++, at = tri * 18;
    v[at] = ax; v[at + 1] = ay; v[at + 2] = d0; v[at + 3] = r0; v[at + 4] = g0 + lift; v[at + 5] = b0 + blue;
    v[at + 6] = bx; v[at + 7] = by; v[at + 8] = d1; v[at + 9] = r1; v[at + 10] = g1 + lift; v[at + 11] = b1 + blue;
    v[at + 12] = cx; v[at + 13] = cy; v[at + 14] = d2; v[at + 15] = r2; v[at + 16] = g2 + lift; v[at + 17] = b2 + blue;
    const uvs = this.scene.uvs;
    if (uvs) {
      // Every face carries inverse depth. A clipped corner's UV comes from
      // the interpolation pool, an intact corner's straight from the skin.
      const u = tri * 12, L = this.layer, w0 = 1 / Math.max(1e-4, z0), w1 = 1 / Math.max(1e-4, z1), w2 = 1 / Math.max(1e-4, z2);
      const mapped = tex || L === GLASS_SURFACE || L === OCEAN_SURFACE || isPigmentSurface(L);
      uvs[u + 3] = uvs[u + 7] = uvs[u + 11] = mapped || isObjectSurface(L) ? L : -1;
      uvs[u + 2] = w0; uvs[u + 6] = w1; uvs[u + 10] = w2;
      if (mapped) {
        const uv = skin || A, a = skin ? s + 1 : k0 + 3, b = skin ? s + 3 : k1 + 3, c = skin ? s + 5 : k2 + 3;
        uvs[u] = uv[a] * w0; uvs[u + 1] = uv[a + 1] * w0;
        uvs[u + 4] = uv[b] * w1; uvs[u + 5] = uv[b + 1] * w1;
        uvs[u + 8] = uv[c] * w2; uvs[u + 9] = uv[c + 1] * w2;
      }
    }
  }
  // 📏 (For a shape the card draws, the nearest of its box's corners stands for its faces in `nearest`, which shares out the next frame's depth: emit.)
  nearestOf(vertices, m, record, display = false) {
    let box = record.box; // (kept on the shape's own record on the card, not looked up by the shape each time: 2026-12-06)
    if (!box) {
      box = [Infinity, Infinity, Infinity, -Infinity, -Infinity, -Infinity];
      for (let i = 0; i < vertices.length; i += 6) for (let k = 0; k < 3; k++) {
        const v = vertices[i + k];
        if (v < box[k]) box[k] = v;
        if (v > box[k + 3]) box[k + 3] = v;
      }
      record.box = box;
    }
    let least = Infinity, far = false;
    for (let c = 0; c < 8; c++) {
      const x = box[c & 1 ? 3 : 0], y = box[c & 2 ? 4 : 1], z = box[c & 4 ? 5 : 2], d = x * m[8] + y * m[9] + z * m[10] + m[11];
      if (d < least) least = d;
      if (d > SPLIT) far = true;
      // Glaze samples the screen mask only within these bounds. The box
      // encloses the display, including when an edge crosses the eye.
      if (display && this.screenBounds) {
        if (d < NEAR) {
          this.includeScreenPoint(-1, -1);
          this.includeScreenPoint(1, 1);
          display = false;
        } else {
          const k = (this.stretch || 1) / d;
          this.includeScreenPoint(
            (x*m[0] + y*m[1] + z*m[2] + m[3]) * this.sx * k + (this.shiftX || 0),
            (x*m[4] + y*m[5] + z*m[6] + m[7]) * this.sy * k + (this.shiftY || 0));
        }
      }
    }
    if (far && least < this.nearest) this.nearest = least > SPLIT ? least : SPLIT;
  }
  // 🖼️ The layers a skin's textures stand on this frame, asked once a texture
  // and not once a triangle (the asking keeps each texture alive, as `draw`'s
  // does). `mark` changes when any of them moves to another layer.
  worn(skin) {
    let w = WORN.get(skin);
    if (!w) {
      const keys = new Set();
      for (let i = 0; i < skin.length; i += SKIN_FLOATS) if (skin[i] >= 0) keys.add(skin[i]);
      w = { keys: [...keys], layers: new Map(), mark: 0 };
      WORN.set(skin, w);
    }
    let mark = 17;
    for (const key of w.keys) {
      const layer = this.textures ? this.textures(key) : -1;
      w.layers.set(key, layer);
      mark = Math.imul(mark ^ (layer + 2), 16777619) ^ key;
    }
    w.mark = mark;
    return w;
  }
  // Whether a field of spheres (goo.mjs) can be drawn as one now.
  get takesGoo() { return !!(this.scene.goo && this.card && !this.immersive && !this.warpStrength && !this.reflect && !(this.planet && this.bends)); }
  draw(vertices, x = 0, y = 0, z = 0, yaw = 0, pitch = 0, scale = 1, roll = 0, fixed = false) {
    const cy = Math.cos(yaw),
      sy = Math.sin(yaw),
      cp = Math.cos(pitch),
      sp = Math.sin(pitch),
      cr = Math.cos(roll),
      sr = Math.sin(roll);
    const f = this.forward,
      r = this.right,
      u = this.up,
      eye = this.eye,
      a = this.input,
      b = this.clipped;
    const near = NEAR;
    // 📺 A screen's green is lifted by 4 so the lens knows its pixels (marks: on for the WebGPU host only).
    const lift = (this.marks && isScreen(vertices) ? 4 : 0) + ((this.card || this.scene.fragmentPortal) && !this.immersive && this.cut && this.aperture ? 8 : 0);
    if (vertices.length >= 216 && !vertices.volumes && !vertices.snow && this.unseen(vertices, x, y, z, yaw, pitch, scale, roll)) return; // (a dozen triangles and up: fewer are as soon drawn as asked about)
    // 🕳️ Inside the ball the land is overhead and all round: what is behind
    // the eye in the flat world may be ahead of it on the ball, so nothing
    // is cut away here, before the bending (`put` cuts after it).
    const whole = this.planet && this.bends && eye.y < this.ground;
    // How many times a shape may be halved: seven, or as many as the view asks for the far land's great squares.
    const halvings = (this.lens && !this.card) || this.planet ? this.halvings || 7 : 0; // (the ball needs its edges halved whether or not the lens is on)
    const skin = skinOf(vertices), A = this.attr;
    this.lift = lift;
    // Compose roll, pitch, yaw and the camera basis once for the entire model.
    const m = this.modelToView, M = this.reflect;
    const dx = (M ? M.ox + M.sx * x : x) - eye.x, dy = y - eye.y, dz = (M ? M.oz + M.sz * z : z) - eye.z;
    for (let row = 0; row < 3; row++) {
      const axis = row === 0 ? r : row === 1 ? u : f;
      // (🪞 Turned over: the shape's own turn is read through the mirror, so its axes are the camera's turned over too.)
      const a0 = M ? axis[0] * M.sx : axis[0], a2 = M ? axis[2] * M.sz : axis[2];
      const across = a0 * cy - a2 * sy;
      const ahead = a0 * sy + a2 * cy;
      const up = axis[1] * cp + ahead * sp;
      const k = row * 4;
      m[k] = (across * cr + up * sr) * scale;
      m[k + 1] = (up * cr - across * sr) * scale;
      m[k + 2] = (ahead * cp - axis[1] * sp) * scale;
      m[k + 3] = dx * axis[0] + dy * axis[1] + dz * axis[2];
    }
    // ❄️ Snow the card keeps as a volume (snow-sim.mjs). The mesh is for hosts without it.
    if (vertices.snow && this.scene.snow && this.card && !this.immersive && !this.warpStrength && !(lift & 4) && !(this.planet && this.bends)) {
      if (M) return;
      this.lift = lift;
      const added = this.scene.snow.add(vertices.snow, m, this);
      this.lift = 0;
      if (added) return;
    }
    // Intact faces already have all three colours and UVs in their source arrays.
    // The perspective divide goes directly to the output when no edge needs clipping.
    const still = !halvings && !this.decay && (this.card || !this.lens) && vertices instanceof Float32Array;
    const flat = still && !(skin && this.textures);
    // 🧱 A shape that stays as it is, where the flat path would draw it, is the card's to draw (resident.mjs): only where it stands goes over.
    // 🖼️ (One that wears textures goes too, its skin beside it: 2026-12-05. `raxResidentSkins = false` keeps those in the page.)
    // The offshore grid updates in place. Each pool sample gets a new mesh,
    // drawn after the swimmers. Loose foam and spray still use the CPU path.
    const ocean = this.ocean?.vertices === vertices && this.resident?.device && this.textures && skin === this.ocean.skin ? this.ocean.revision : 0;
    const sheet = vertices === this.poolSheet && skin?.[0] === OCEAN_SURFACE && !!this.textures;
    const water = ocean || sheet;
    const dressed = skin && skin[0] !== GLASS_SURFACE && (skin[0] !== OCEAN_SURFACE || water) && globalThis.raxResidentSkins !== false && skin.length === (vertices.length / 18) * SKIN_FLOATS;
    if (this.resident && still && (!skin || dressed) && !whole && this.card && !this.immersive && !this.warpStrength &&
        (!(lift & 4) || SCREENS.get(vertices)) &&
        // The pool streams the active part of a reusable, often larger buffer.
        // Its record follows the view, unlike static meshes keyed by their array.
        this.resident.scene === this.scene && (sheet || (vertices.byteOffset === 0 && vertices.byteLength === vertices.buffer.byteLength)) &&
        !(this.skyLayer && skin) &&
        this.resident.add(vertices, m, lift, this.blueMark, this, skin, skin && !water ? this.worn(skin) : null, this.skyLayer || 0, ocean, sheet)) {
      if (fixed && vertices.length >= MIN_SKIP * 18) {
        const pieces = piecesOf(vertices), stretch = this.stretch || 1;
        if (pieces) trimArena(this.resident, pieces, m, Math.abs(scale), this.sx * stretch, this.sy * stretch, this.shiftX || 0, this.shiftY || 0, this.eyeBounds);
      }
      // The grid surrounds the viewer out to the horizon. Use the full
      // depth range without rescanning every vertex for a bounding box.
      if (water) this.nearest = Math.min(this.nearest, SPLIT);
      else if (!this.skyLayer) this.nearestOf(vertices, m, this.resident.last, !!(lift & 4));
      this.lift = 0;
      return;
    }
    const stretch = this.card ? this.stretch || 1 : 1;
    const scaleX = this.sx * stretch, scaleY = this.sy * stretch;
    const shiftX = this.shiftX || 0, shiftY = this.shiftY || 0;
    this.layer = -1;
    // 🧩 A large shape that stays as it is is asked about a piece at a time (CHUNK faces, in the order they were made): a piece whose ball is outside the view is passed over without turning its corners. The portrait's long lens sees a sliver of the arena, and turned all of it ten times a second (2026-12-06: as much work as the main view's own).
    // The mirror's cut of the stone bowl is fixed too. Its narrow crop
    // sees only a fraction of the textured wall.
    const pieces = (flat || (fixed && still)) && !whole && !this.warpStrength && vertices.length >= CHUNK * 18 * 8 ? piecesOf(vertices) : null;
    const pr = pieces ? Math.abs(scale) : 0;
    // Every goo field owns a consecutive run of fallback orbs. A host with
    // a field pass can replace the whole run, including within a mixed model.
    const volumes = vertices.volumes && this.takesGoo && !(lift & 4) ? vertices.volumes : null;
    const direct = still && !this.warpStrength && (this.card || this.scene.fragmentPortal || !this.cut);
    let volume = 0, previousKey = NaN;
    for (let i = 0; i < vertices.length; i += 18) {
      if (volumes && volumes[volume]?.start === i) {
        const field = volumes[volume++];
        if (this.scene.goo.add(field, m, scale, this)) {
          i = field.end - 18;
          continue;
        }
      }
      if (pieces && i % (CHUNK * 18) === 0) {
        const out = outside(pieces, i / (CHUNK * 18) * 4, m, pr, scaleX, scaleY, shiftX, shiftY, near, this.eyeBounds);
        if (out) { i += CHUNK * 18 - 18; continue; }
      }
      // Check depth first. Only fill the scratch polygon for clipping,
      // warps, portal cuts and the curved projection.
      const x0 = vertices[i], y0 = vertices[i + 1], z0 = vertices[i + 2];
      const x1 = vertices[i + 6], y1 = vertices[i + 7], z1 = vertices[i + 8];
      const x2 = vertices[i + 12], y2 = vertices[i + 13], z2 = vertices[i + 14];
      const d0 = x0 * m[8] + y0 * m[9] + z0 * m[10] + m[11];
      const d1 = x1 * m[8] + y1 * m[9] + z1 * m[10] + m[11];
      const d2 = x2 * m[8] + y2 * m[9] + z2 * m[10] + m[11];
      if (!whole && !this.warpStrength && d0 < near && d1 < near && d2 < near) continue;
      const vx0 = x0 * m[0] + y0 * m[1] + z0 * m[2] + m[3], vy0 = x0 * m[4] + y0 * m[5] + z0 * m[6] + m[7];
      const vx1 = x1 * m[0] + y1 * m[1] + z1 * m[2] + m[3], vy1 = x1 * m[4] + y1 * m[5] + z1 * m[6] + m[7];
      const vx2 = x2 * m[0] + y2 * m[1] + z2 * m[2] + m[3], vy2 = x2 * m[4] + y2 * m[5] + z2 * m[6] + m[7];
      const s = skin ? (i / 18) * SKIN_FLOATS : -1;
      // Adjacent triangles usually share a material. Resolve it once per
      // run, including in the mirror where every face is projected here.
      if (skin && skin[s] !== previousKey) {
        const key = previousKey = skin[s];
        this.layer = isObjectSurface(key) ? key : (key === GLASS_SURFACE || key === OCEAN_SURFACE)
          ? (this.textures ? key : -1) : this.textures && key >= 0 ? this.textures(key) : -1;
      }
      if (direct && d0 >= near && d1 >= near && d2 >= near) {
        const px = vx0 * scaleX / d0 + shiftX, py = vy0 * scaleY / d0 + shiftY;
        const qx = vx1 * scaleX / d1 + shiftX, qy = vy1 * scaleY / d1 + shiftY;
        const rx = vx2 * scaleX / d2 + shiftX, ry = vy2 * scaleY / d2 + shiftY;
        const edge = this.eyeBounds ? this.eyeEdge(Math.min(d0,d1,d2)) : 1;
        if ((px < -edge && qx < -edge && rx < -edge) || (px > edge && qx > edge && rx > edge) ||
            (py < -edge && qy < -edge && ry < -edge) || (py > edge && qy > edge && ry > edge)) continue;
        if (this.scene.triangleCount >= this.scene.maxTriangles) { this.overflow = true; return; }
        this.emit(px, py, d0, qx, qy, d1, rx, ry, d2, i + 3, i + 9, i + 15, 1, vertices, skin, s);
        continue;
      }
      a[0] = vx0; a[1] = vy0; a[2] = d0;
      a[3] = vx1; a[4] = vy1; a[5] = d1;
      a[6] = vx2; a[7] = vy2; a[8] = d2;
      if (this.warpStrength) {
        // Each real face separates around its own centroid and streams along the view ray.
        const cx = (a[0] + a[3] + a[6]) / 3, cy = (a[1] + a[4] + a[7]) / 3, cz = (a[2] + a[5] + a[8]) / 3;
        const amount = this.warpStrength, shrink = 1 - amount * 0.72;
        for (let k = 0; k < 9; k += 3) {
          a[k] = (a[k] - cx) * shrink + cx * (1 + amount * 0.44);
          a[k+1] = (a[k+1] - cy) * shrink + cy * (1 + amount * 0.44);
          a[k+2] = (a[k+2] - cz) * shrink + cz * (1 - amount * 0.28);
        }
      }
      if (!this.card && !this.scene.fragmentPortal && this.cut && this.veils(a)) continue;
      if (!whole && a[2] < near && a[5] < near && a[8] < near) continue;
      // The triangle's three corners: records 0, 5 and 10 (their colours, and their places on its texture if it wears one).
      readCorners(A, vertices, i, skin, s, this.layer);
      this.top = 3 * ATTR;
      // Only triangles that straddle the plane need a clipping polygon.
      if (whole || (a[2] >= near && a[5] >= near && a[8] >= near)) {
        if (this.scene.triangleCount >= this.scene.maxTriangles) { this.overflow = true; return; }
        this.put(a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], a[8], 0, ATTR, 2 * ATTR, halvings);
        continue;
      }
      let count = 0;
      const ba = this.clipAttr;
      for (let j = 0; j < 3; j++) {
        const k = j * 3,
          prev = ((j + 2) % 3) * 3,
          inside = a[k + 2] >= near,
          was = a[prev + 2] >= near;
        if (inside !== was) {
          const t = (near - a[prev + 2]) / (a[k + 2] - a[prev + 2]);
          ba[count / 3] = this.mix(((j + 2) % 3) * ATTR, j * ATTR, t);
          b[count++] = a[prev] + (a[k] - a[prev]) * t;
          b[count++] = a[prev + 1] + (a[k + 1] - a[prev + 1]) * t;
          b[count++] = near;
        }
        if (inside) {
          ba[count / 3] = j * ATTR;
          b[count++] = a[k];
          b[count++] = a[k + 1];
          b[count++] = a[k + 2];
        }
      }
      // What is left of the triangle, as a fan, each part put on the screen.
      for (let j = 3; j < count - 3; j += 3) {
        // (How short an edge must be is one rule for the whole frame, `fine`,
        // so two shapes that share an edge always halve it alike and no crack
        // opens; the view sets it from how full the last frame was.)
        if (this.scene.triangleCount >= this.scene.maxTriangles) { this.overflow = true; return; } // (by the count, never by the flag: that is only lowered where shadows are cast)
        this.put(b[0], b[1], b[2], b[j], b[j + 1], b[j + 2], b[j + 3], b[j + 4], b[j + 5], ba[0], ba[j / 3], ba[j / 3 + 1], halvings);
      }
    }
    this.layer = -1;
    this.lift = 0;
  }
}
