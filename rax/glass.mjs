// 🪞 The glass (2026-12-09, @jeffrey: "lets remove that and do a standard
// 'glass mirror' in middle of bowl that reflects everything and applies a bit
// of shader on its surface … and see if we can keep the smothenss then?";
// "stand it by the mat"): a tall pane of silvered glass on the court, just
// north of the trampoline, a mirror on both its faces, solid as a wall.
//
// What it shows is the world drawn a second time, from the eye reflected
// through the glass's plane (`glassCamera`), on the card into a picture of
// its own (lens-host.mjs replayTarget, `mirror`), which the pane's pixels read
// at their own place on the screen: a point on a mirror is where what it
// reflects is seen. Nothing is read back off the canvas. (The mirror on the
// pavilion before it did, a few times a second, and in a Mac's WebKit that put
// the frames on the screen unevenly: ac-window.mjs.)
//
// What stands behind the glass, as the eye sees it, is cut out of the second
// drawing (`beyondGlass`): the reflected eye is behind the glass, and from
// there it would stand between that eye and the glass and hide what the glass
// shows (the bowl's far bank across the foot of it).
//
// 🔫 It breaks (2026-12-12, @jeffrey: "can we actually remove that hall from
// rax / and focus on our single mirror implementation? / and make it
// breakable too but give it a respawn time if it breaks"). A round that meets
// the pane breaks it (match.mjs: a `glass` event, and `glassBroken` in the
// room's snapshot) and is spent. Its glass falls to the court as shards
// (`shardsFrom`, `stepShards`, `shardMesh`: the hall of mirrors' shards, which
// this took over), each a small mirror that tumbles and catches the sky and
// the sun. While it is broken the rim stands empty, with teeth of glass left
// in it (`glassTeeth`): seen through, shot through and walked through. It is
// whole again GLASS_HEAL seconds after it broke, once nobody stands in it.
//
// 💥 A body breaks it too (2026-12-12, @jeffrey: "i just gibbed from a board
// smash / crash into mirror", "that shudl have crashed mirror and spread
// bklood everywhere", "and is houdl have scramed too", "and i wish it shuled
// the replay in slow mo??"): one that slams into it at GLASS_SMASH mph or more
// goes through it (match.mjs landBody). The body screams; if the slam ends it,
// its blood is thrown over the court on both sides of the rim, and its own
// screen shows the crash again, slowly (death-reel.mjs deathCuts).
import { acrossPlane } from './platform-material.mjs';
import { mirrorAbout } from './marble-mirror.mjs';
import { GLASS_SURFACE, setSkin } from './skin.mjs';
import { bowlRay } from './skate-bowl.mjs';
import { WALK } from './bowl-walk.mjs';

// Where it stands: its middle across (x) and its plane (z), in the room's
// metres; how wide and how tall the whole of it is, rim and all; how thick;
// and the rim's breadth. It stands on the court (y 0: skate-bowl.mjs), 6.6 m
// north of the mat's middle (trampoline.mjs BOWL_TRAMPOLINE: its near end a
// metre off the mat's rim, as it was 4.8 m north of the mat half as wide),
// clear of the ring the bodies arrive on (world.mjs BOWL_SPAWN).
export const GLASS = Object.freeze({ x: 0, z: 6.6, yaw: 66 * Math.PI / 180, w: 4, h: 5, thick: 0.1, rim: 0.08 });

// Landscape listening tablet, east of the glass and facing the mat.
export const BOWL_TABLET = Object.freeze({x:2.83, y:1.17, z:7.84});
export const STAMPLE_TABLET = Object.freeze({...BOWL_TABLET, x:BOWL_TABLET.x + 1.12});
export const BEAT_TABLET = Object.freeze({...BOWL_TABLET, x:BOWL_TABLET.x + 2.24});
export const tabletFeet = [BOWL_TABLET, STAMPLE_TABLET, BEAT_TABLET].map(({x,z}) =>
  Object.freeze({type:'box', xMin:x-.30, xMax:x+.30, yMin:0, yMax:.94, zMin:z-.25, zMax:z+.25}));
export const [tabletFoot] = tabletFeet;

// The KidLisp score describes the same pane and four frame rails as the live mirror.
const halfWidth = GLASS.w / 2, halfDepth = GLASS.thick / 2, lip = halfDepth + 0.01;
const inside = halfWidth - GLASS.rim, top = GLASS.h - GLASS.rim;
export const glassSource = `; Bowl mirror
(ink 158 173 184)
(slab ${-inside} ${GLASS.rim} ${-halfDepth} ${inside} ${top} ${halfDepth})
(ink 43 48 56)
(slab ${-halfWidth} 0 ${-lip} ${-inside} ${GLASS.h} ${lip})
(slab ${inside} 0 ${-lip} ${halfWidth} ${GLASS.h} ${lip})
(slab ${-inside} 0 ${-lip} ${inside} ${GLASS.rim} ${lip})
(slab ${-inside} ${top} ${-lip} ${inside} ${GLASS.h} ${lip})`;

// 🧱 Solid (world.mjs roofBoxes, the bare roof's): bodies stop at it as at a wall.
const sin = Math.sin(GLASS.yaw), cos = Math.cos(GLASS.yaw);
const normal = [sin, 0, cos], offset = sin * GLASS.x + cos * GLASS.z;
export const glassDistance = (x,z) => sin*x + cos*z - offset;
function panePoint(u,d) {
  return [GLASS.x + cos*u + sin*d, GLASS.z - sin*u + cos*d];
}
// 🔫 Breaking (above).
export const GLASS_HEAL = 40; // seconds a broken glass stays broken
export const GLASS_SMASH = 16; // mph into it at which a body breaks it (7 m/s: a run does not, a board does)
export const glassNormal = Object.freeze({ x: sin, y: 0, z: cos }); // (the way its north face looks)
const paneAcross = (x, z) => cos * (x - GLASS.x) - sin * (z - GLASS.z); // (metres along the pane from its middle)
// Whether a point is at the pane, within `slack` metres of its faces (a round's place when it meets it) and `pad` of its sides (a body standing in the empty rim).
export const glassAt = (p, slack = 0.12, pad = 0) => Math.abs(paneAcross(p.x, p.z)) <= GLASS.w / 2 + pad && p.y >= 0 && p.y <= GLASS.h + pad && Math.abs(glassDistance(p.x, p.z)) <= GLASS.thick / 2 + slack;
// The point of the pane nearest a place (a body's, when it goes through): on its plane, inside its rim.
export function glassPoint(p) {
  const u = Math.max(-GLASS.w / 2 + GLASS.rim, Math.min(GLASS.w / 2 - GLASS.rim, paneAcross(p.x, p.z))), [x, z] = panePoint(u, 0);
  return { x, y: Math.max(0.3, Math.min(GLASS.h - 0.2, p.y)), z };
}
function paneBox(left,right) {
  const [x,z] = panePoint((left+right)/2,0);
  const hx = (cos*(right-left) + sin*GLASS.thick)/2, hz = (sin*(right-left) + cos*GLASS.thick)/2;
  return {type:'box',xMin:x-hx,xMax:x+hx,yMin:0,yMax:GLASS.h,zMin:z-hz,zMax:z+hz,glass:true};
}
const solids = Array.from({length:16},(_,i)=>paneBox(GLASS.w*(i/16-.5),GLASS.w*((i+1)/16-.5)));
// 🧹 The glass is out of the bowl for launch (2026-12-13, @jeffrey: "lets remove tramp and smg and butterfly wings and mirror right now and rox from the raxbowl i wanna focus on basics for launch"): true stands it up again.
export const GLASS_STANDS = false;
const none = [];
export function glassBoxes() { return GLASS_STANDS ? solids : none; }

export const bowlMirror = Object.freeze({
  id: 'bowl-mirror', name: 'Bowl mirror', code: '7aw',
  x: GLASS.x, y: GLASS.h / 2, z: GLASS.z, box: paneBox(-halfWidth,halfWidth),
  description: 'Freestanding, double-sided mirror beside the trampoline in the center of the bowl.',
});

// 🎨 How it is drawn, in its own metres (x across, y up from the court, z
// through it; drawn at GLASS.x, 0, GLASS.z): `live`, its two faces as glass
// (GLASS_SURFACE: the card's shader reads the second drawing there); `plain`,
// the same two faces silvered grey, where there is no second drawing (the 2D
// canvas, a headset, the glass out of sight); and `rim`, dark metal round them.
const RIM_INK = [0.17, 0.18, 0.22], PLAIN_INK = [0.62, 0.68, 0.72];
let meshes;
export function glassMeshes() {
  if (meshes) return meshes;
  const { w, h, thick, rim } = GLASS, hw = w / 2, ht = thick / 2, live = [], skin = [], plain = [], frame = [];
  const corner = (out, [x, y, z], [r, g, b]) => out.push(x, y, z, r, g, b);
  const quad = (out, a, b, c, d, ink) => { for (const p of [a, b, c, a, c, d]) corner(out, p, ink); };
  // The faces: inside the rim, a centimetre under its edge on either side.
  const L = -hw + rim, R = hw - rim, B = rim, T = h - rim;
  for (const z of [-ht, ht]) {
    const face = [[L, B, z], [R, B, z], [R, T, z], [L, T, z]];
    quad(live, ...face, [1, 1, 1]);
    quad(plain, ...face, PLAIN_INK);
    // (each triangle: the surface, and u, v at its corners: metres from the pane's lower left)
    for (const tri of [[0, 1, 2], [0, 2, 3]]) skin.push(GLASS_SURFACE, ...tri.flatMap((k) => [face[k][0] + hw, face[k][1]]));
  }
  // The rim: four bars, a little deeper than the glass, each face shaded by the way it faces (lit from over it).
  const bar = (x0, x1, y0, y1) => {
    const z0 = -ht - 0.01, z1 = ht + 0.01, shade = (k) => RIM_INK.map((v) => v * k);
    quad(frame, [x0, y1, z0], [x1, y1, z0], [x1, y1, z1], [x0, y1, z1], shade(1.5)); // over
    quad(frame, [x0, y0, z1], [x1, y0, z1], [x1, y0, z0], [x0, y0, z0], shade(0.6)); // under
    quad(frame, [x0, y0, z0], [x1, y0, z0], [x1, y1, z0], [x0, y1, z0], shade(1)); // south
    quad(frame, [x1, y0, z1], [x0, y0, z1], [x0, y1, z1], [x1, y1, z1], shade(1)); // north
    quad(frame, [x0, y0, z1], [x0, y0, z0], [x0, y1, z0], [x0, y1, z1], shade(0.8)); // west
    quad(frame, [x1, y0, z0], [x1, y0, z1], [x1, y1, z1], [x1, y1, z0], shade(0.8)); // east
  };
  bar(-hw, L, 0, h); bar(R, hw, 0, h); bar(L, R, 0, B); bar(L, R, T, h);
  meshes = { live: new Float32Array(live), plain: new Float32Array(plain), rim: new Float32Array(frame) };
  setSkin(meshes.live, new Float32Array(skin));
  return meshes;
}

// Twelve silvered stone faces share a vertical virtual mirror. Keep the
// curved edges and grout, but give a standing player an upright reflection.
// Place the virtual backing behind the uppermost row. A player walking
// up the curved bank can cross the lower tiles' z while still facing it.
const tilePlane = 13.65;
// The crop and cut checks must include the outer corners of the stones,
// which extend beyond the centers used to select whole panels.
const bank = { w: 6, h: 4.2, near: 11, low: .6 };
// The pool ends at the curved stones, short of the dry mirror's backing.
// Reflect across the chord where the water reaches the outer panels, or
// a strip of dry floor shows between the two waterlines. Ease back to the
// backing in the shallows and leave room for a head against the glass.
function bankPlane(z, level) {
  if (!(level > 0)) return tilePlane;
  const edge = bowlRay({x:bank.w/2,y:level,z:0}, {x:0,y:0,z:1}, tilePlane, WALK.inner);
  if (!edge) return tilePlane;
  const plane = Math.min(tilePlane, Math.max(edge.t, z + .6));
  const t = Math.min(1, level / (2 * bank.low));
  return tilePlane + (plane - tilePlane) * t*t*(3-2*t);
}
export function cutsBankGlass(c) {
  return c.xMin < bank.w/2 && c.xMax > -bank.w/2 && c.zMax > bank.near &&
    c.zMin < tilePlane && c.yMin < bank.h && c.yMax > 0;
}
export function bankGlassVisible(projector, mesh, half) {
  return projector.eye.z < half && !projector.unseen(mesh,0,0,0,0,0,1,0);
}
// A small reflection can keep its last picture for a few frames when the
// main camera is struggling. Reproject its crop each frame and redraw on
// a turn, a close-up or a change in scale. Never hold a full-screen pass.
export function refreshBankGlass(level, age, previous, crop) {
  if (level < 2 || !previous || age < 0 || age >= (level === 2 ? 33 : level === 3 ? 50 : 80)) return true;
  const [x, y, w, h] = crop;
  return w*h > .16 || Math.abs(x-previous[0]) > .12*w || Math.abs(y-previous[1]) > .12*h ||
    Math.abs(w-previous[2]) > .1*w || Math.abs(h-previous[3]) > .1*h;
}
export function bankGlass() {
  const vertices=[], skin=[];
  function face(a,b,c,center) {
    // A tile split at the lip still belongs to its original mirror panel.
    const origin = center || a;
    if(Math.abs(origin[0])>2.2 || origin[2]<bank.near || origin[1]<bank.low || origin[1]>3.5) return;
    skin.push(GLASS_SURFACE);
    for(const [x,y,z] of [a,b,c]) {
      vertices.push(x,y+.007,z-.012,1,1,1);
      // Keep the outer panels inside the shared glass shader's bevel.
      skin.push(GLASS.w * (.5 + x/bank.w),y+.4);
    }
  }
  function mesh() {
    const live=new Float32Array(vertices);
    setSkin(live,new Float32Array(skin));
    return live;
  }
  return {face,mesh};
}

// 📷 The second drawing's camera: the eye's, reflected through the glass's
// plane, and aimed at only the part of the picture the glass covers (`crop`,
// below), so the whole of the second drawing's picture is spent on the glass
// and what lies outside it is not drawn at all.
export function glassCamera(target, source, crop = FULL, tiles=false, poolLevel=0) {
  if(tiles) mirrorAbout(target,source,[0,0,1],bankPlane(source.eye.z, poolLevel));
  else mirrorAbout(target, source, normal, offset);
  aimCrop(target, crop);
}
// Spend a second drawing's whole picture on one part of the view.
export function aimCrop(target, [cx, cy, hx, hy]) {
  target.sx /= hx; target.sy /= hy;
  target.shiftX = (target.shiftX - cx) / hx; target.shiftY = (target.shiftY - cy) / hy;
}
// 🔲 Where the glass is in the eye's flat picture (the card's, -1 … 1, as
// Projector.draw puts a corner there): its middle and half its breadth and
// height, a little over all round for the swell; the whole picture when a
// corner of it is behind the eye.
export const FULL = Object.freeze([0, 0, 1, 1]);
export function glassCrop(v, tiles=false) {
  const { w, h } = tiles ? bank : GLASS, corners = [];
  const depths = tiles ? [bank.near,tilePlane] : [-GLASS.thick/2,GLASS.thick/2];
  for (const across of [-w/2,w/2]) for (const cy of [0, h]) for (const d of depths) {
    const [cx,cz] = tiles ? [across,d] : panePoint(across,d);
    corners.push([cx, cy, cz]);
  }
  return cropTo(v, corners) || FULL;
}
// The same for any corners in the room's metres. Null when none of them is in the picture.
export function cropTo(v, corners) {
  const stretch = v.card ? v.stretch || 1 : 1, sx = v.sx * stretch, sy = v.sy * stretch, ox = v.shiftX || 0, oy = v.shiftY || 0;
  const e = v.eye, r = v.right, u = v.up, f = v.forward;
  let x0 = Infinity, x1 = -Infinity, y0 = Infinity, y1 = -Infinity;
  for (const [cx, cy, cz] of corners) {
    const dx = cx - e.x, dy = cy - e.y, dz = cz - e.z, depth = dx * f[0] + dy * f[1] + dz * f[2];
    if (depth < 0.05) return FULL;
    const px = ((dx * r[0] + dy * r[1] + dz * r[2]) / depth) * sx + ox, py = ((dx * u[0] + dy * u[1] + dz * u[2]) / depth) * sy + oy;
    x0 = Math.min(x0, px); x1 = Math.max(x1, px); y0 = Math.min(y0, py); y1 = Math.max(y1, py);
  }
  const padX = 0.02 + 0.04 * (x1 - x0), padY = 0.02 + 0.04 * (y1 - y0);
  x0 = Math.max(-1, x0 - padX); x1 = Math.min(1, x1 + padX); y0 = Math.max(-1, y0 - padY); y1 = Math.min(1, y1 + padY);
  if (!(x1 - x0 > 1e-3 && y1 - y0 > 1e-3)) return null;
  return [(x0 + x1) / 2, (y0 + y1) / 2, (x1 - x0) / 2, (y1 - y0) / 2];
}

// ✂️ What of a mesh, posed, is on the eye's side of the glass (`side`: +1,
// the eye north of it; -1, south): only that is in the glass. A mesh's last
// cut is kept, one for each side, so what stands still (the bowl) is cut once.
const cuts = [new WeakMap(), new WeakMap(), new WeakMap(), new WeakMap()];
export function beyondGlass(made, side, x, y, z, yaw, pitch, scale, roll, tiles=false, wall=false) {
  const kept = cuts[tiles ? (wall ? 2 : 3) : side > 0 ? 1 : 0], was = kept.get(made);
  if (was && was.x === x && was.y === y && was.z === z && was.yaw === yaw && was.pitch === pitch && was.scale === scale && was.roll === roll) return was.out;
  // Cut the stone back to the foot of the bank. People and objects can
  // stand on the slope between that cut and the silver backing.
  const out = tiles ? acrossPlane(made,0,0,-1,wall ? -11.25 : -tilePlane,x,y,z,yaw,pitch,scale,roll)
    : acrossPlane(made, side*sin, 0, side*cos, side * offset + GLASS.thick / 2, x, y, z, yaw, pitch, scale, roll);
  if (out && out !== made) kept.set(made, { x, y, z, yaw, pitch, scale, roll, out });
  return out;
}

// 🦷 What is left in the rim of a broken glass: slivers along its four inner
// edges, silvered, in the glass's own metres (as `glassMeshes`).
let teeth;
export function glassTeeth() {
  if (teeth) return teeth;
  const { w, h, rim } = GLASS, L = -w / 2 + rim, R = w / 2 - rim, B = rim, T = h - rim, out = [];
  let seed = 2654435761;
  const roll = () => ((seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0) / 4294967296);
  const tri = (a, b, c, ink) => { for (const p of [a, b, c]) out.push(p[0], p[1], 0, ...ink); };
  for (let k = 0; k < 44; k++) {
    const edge = k % 4, t = roll(), s = 0.05 + roll() * 0.14, l = 0.12 + roll() * 0.5, ink = k % 3 ? [0.62, 0.73, 0.78] : [0.81, 0.87, 0.9];
    if (edge === 0) { const x = L + t * (R - L); tri([x - s, B], [x + s, B], [x + (roll() - 0.5) * s, B + l], ink); }
    else if (edge === 1) { const x = L + t * (R - L); tri([x - s, T], [x + s, T], [x + (roll() - 0.5) * s, T - l], ink); }
    else if (edge === 2) { const y = B + t * (T - B); tri([L, y - s], [L, y + s], [L + l * 0.7, y + (roll() - 0.5) * s], ink); }
    else { const y = B + t * (T - B); tri([R, y - s], [R, y + s], [R - l * 0.7, y + (roll() - 0.5) * s], ink); }
  }
  return (teeth = new Float32Array(out));
}

// ✨ Shards: what the broken glass throws on the court. Each is a triangle of
// mirror a few centimetres to a few decimetres across: some from round where
// the round went in, the rest from all over the pane, thrown the way the
// round was going, tumbling, falling, skittering on the court and lying there.
const COURT_RGB = [0.72, 0.71, 0.69];
const SHARD_LIFE = 14, SHARDS_NEAR = 24, SHARDS_EACH = 70, SHARDS_MOST = 260;
export function shardsFrom(at, dir, seed = 1) {
  let h = (seed * 2654435761 + 40503) >>> 0;
  const roll = () => ((h = (Math.imul(h, 1664525) + 1013904223) >>> 0) / 4294967296);
  const { w, h: tall, rim } = GLASS, u0 = -w / 2 + rim, u1 = w / 2 - rim, y0 = rim, y1 = tall - rim;
  const through = (dir?.x || 0) * sin + (dir?.z || 0) * cos, way = through < 0 ? -1 : 1; // (out of the face the round did not come in at)
  const hit = paneAcross(at.x, at.z);
  const out = [];
  for (let k = 0; k < SHARDS_EACH; k++) {
    const near = k < SHARDS_NEAR, size = k % 5 === 0 ? 0.24 + roll() * 0.3 : 0.05 + roll() ** 2 * 0.22, far = roll() ** 1.5 * 0.5;
    const u = near ? Math.min(u1, Math.max(u0, hit + (roll() - 0.5) * 2 * far)) : u0 + roll() * (u1 - u0);
    const py = near ? Math.min(y1, Math.max(y0, at.y + (roll() - 0.5) * 2 * far)) : y0 + roll() * (y1 - y0);
    const out1 = (near ? 0.6 + roll() * 2.4 : 0.1 + roll() * 1.1) * (roll() < 0.85 ? way : -way), push = 0.4 + roll() * 1.6, side = (roll() - 0.5) * 1.2;
    const [px, pz] = panePoint(u, Math.sign(out1) * 0.06);
    out.push({
      x: px, y: py, z: pz,
      vx: sin * out1 + cos * side + (dir?.x || 0) * push * 0.3,
      vy: (roll() - 0.3) * 1.6,
      vz: cos * out1 - sin * side + (dir?.z || 0) * push * 0.3,
      a: roll() * 6.28, b: roll() * 6.28, c: roll() * 6.28,
      wa: (roll() - 0.5) * 22, wb: (roll() - 0.5) * 22, wc: (roll() - 0.5) * 22,
      // (its corners, in its own plane)
      shape: [[-size * (0.3 + roll() * 0.7), -size * 0.5], [size * (0.3 + roll() * 0.7), -size * (0.2 + roll() * 0.4)], [(roll() - 0.5) * size, size * (0.4 + roll() * 0.6)]],
      age: 0, still: false,
    });
  }
  return out;
}
// Moves the shards on by `dt` seconds, in place; those that have lain long enough are gone. `ground(x, z)`: the height under a shard (the court's, 0, unless told).
export function stepShards(list, dt, ground = null) {
  for (const s of list) {
    s.age += dt;
    if (s.still) continue;
    s.vy -= 9.8 * dt;
    s.x += s.vx * dt; s.y += s.vy * dt; s.z += s.vz * dt;
    s.a += s.wa * dt; s.b += s.wb * dt; s.c += s.wc * dt;
    const floor = (ground ? ground(s.x, s.z) : 0) + 0.004;
    if (s.y < floor) {
      s.y = floor;
      if (Math.abs(s.vy) < 0.6) {
        // Down: it falls flat (tipped a quarter turn, its face up or down) and turns only about the up axis.
        const flat = Math.round((s.b - Math.PI / 2) / Math.PI) * Math.PI + Math.PI / 2;
        s.vx *= 0.6; s.vz *= 0.6; s.vy = 0; s.wb = 0; s.wc *= 0.5;
        s.b += (flat - s.b) * Math.min(1, dt * 30);
        if (Math.hypot(s.vx, s.vz) < 0.05) { s.still = true; s.b = flat; }
      } else { s.vy *= -0.3; s.vx *= 0.7; s.vz *= 0.7; s.wa *= 0.7; s.wb *= -0.7; s.wc *= 0.7; }
    }
  }
  for (let i = list.length - 1; i >= 0; i--) if (list[i].age > SHARD_LIFE) list.splice(i, 1);
  if (list.length > SHARDS_MOST) list.splice(0, list.length - SHARDS_MOST);
}
// 🌈 The shards as one mesh in the room's metres (18 numbers a triangle: a corner's place and colour,
// three corners), each lit as a small mirror: the sky it turns to the eye, toward the zenith as it looks
// up, the court's grey as it looks down, and the sun as a white flash when it lines up. `look` is
// { eye: {x, y, z}, horizon: [r, g, b], zenith: [r, g, b], sun: {x, y, z} | null } (colours 0 … 1).
export function shardMesh(list, look, into = null) {
  const n = list.length * 18, mesh = into && into.length >= n ? into.subarray(0, n) : new Float32Array(n);
  const { eye, horizon, zenith, sun } = look;
  let o = 0;
  for (const s of list) {
    const ca = Math.cos(s.a), sa = Math.sin(s.a), cb = Math.cos(s.b), sb = Math.sin(s.b), cc = Math.cos(s.c), sc = Math.sin(s.c);
    // (Its plane's two axes and its normal: roll c in the plane, tip b about x, turn a about y.)
    const rot = (x, y, z) => { const y1 = y * cb - z * sb, z1 = y * sb + z * cb; return [x * ca + z1 * sa, y1, -x * sa + z1 * ca]; };
    const U = rot(cc, sc, 0), V = rot(-sc, cc, 0), N = rot(0, 0, 1);
    let dx = s.x - eye.x, dy = s.y - eye.y, dz = s.z - eye.z;
    const l = Math.hypot(dx, dy, dz) || 1; dx /= l; dy /= l; dz /= l;
    const dn = dx * N[0] + dy * N[1] + dz * N[2];
    const rx = dx - 2 * dn * N[0], ry = dy - 2 * dn * N[1], rz = dz - 2 * dn * N[2];
    const up = Math.max(0, Math.min(1, ry));
    let r, g, b;
    if (ry >= 0) { r = horizon[0] + (zenith[0] - horizon[0]) * up; g = horizon[1] + (zenith[1] - horizon[1]) * up; b = horizon[2] + (zenith[2] - horizon[2]) * up; }
    else { const k = 0.82 + 0.12 * (1 + ry); r = COURT_RGB[0] * k; g = COURT_RGB[1] * k; b = COURT_RGB[2] * k; } // (looking down it holds the court's grey)
    const flash = sun ? Math.max(0, rx * sun.x + ry * sun.y + rz * sun.z) ** 160 : 0;
    // (Silvered glass: a little green, and its edge's own pale line where it is seen edge on.)
    const edge = 1 - Math.abs(dn);
    r = Math.min(1, r * 0.9 + flash + edge * edge * 0.15); g = Math.min(1, g * 0.96 + flash + edge * edge * 0.18); b = Math.min(1, b * 0.9 + flash + edge * edge * 0.16);
    for (const [px, py] of s.shape) {
      mesh[o++] = s.x + U[0] * px + V[0] * py; mesh[o++] = s.y + U[1] * px + V[1] * py; mesh[o++] = s.z + U[2] * px + V[2] * py;
      mesh[o++] = r; mesh[o++] = g; mesh[o++] = b;
    }
  }
  return mesh;
}

// 🖌️ The glass's own pixel, for the card's world shader (`wgsl`: lens-host.mjs;
// else GLSL, lens-host-gl.mjs). uv: its metres on the pane; place: the point
// in the eye's space, and dx, dy how it runs across the picture (uvx, uvy,
// how uv does); scale, shift: the picture's (where a way out from the eye falls
// on it, as the floor's mirror reads it); lamp: the sun's way; sky: its
// colour, and in the fourth how lit the day is; crop: the part of the picture
// the second drawing covers (`glassCrop`). The second drawing is
// `mirrorPicture`, which the shader has already.
export function glassShader(wgsl) {
  const v2 = wgsl ? 'vec2f' : 'vec2', v3 = wgsl ? 'vec3f' : 'vec3', n = (x) => x.toFixed(3);
  const f = wgsl ? 'let' : 'float', l2 = wgsl ? 'let' : 'vec2', l3 = wgsl ? 'let' : 'vec3', m3 = wgsl ? 'var' : 'vec3';
  const fn = (name, args, out) => wgsl
    ? `fn ${name}(${args.map(([a, t]) => `${a}: ${t}`).join(', ')}) -> ${out}`
    : `${out} ${name}(${args.map(([a, t]) => `${t} ${a}`).join(', ')})`;
  const read = (p) => wgsl
    ? `textureSampleLevel(mirrorPicture, pixel, clamp(${p} * vec2f(.5, -.5) + .5, vec2f(0.), vec2f(1.)), 0.).rgb`
    : `textureLod(mirrorPicture, clamp(${p} * .5 + .5, 0., 1.), 0.).rgb`;
  const one = wgsl ? 'f32' : 'float', { w, h, rim } = GLASS;
  return `
${fn('glassHash', [['p', v2]], one)} { return fract(sin(dot(p, ${v2}(127.1, 311.7))) * 43758.5453); }
${fn('glassNoise', [['p', v2]], one)} {
  ${l2} i = floor(p); ${l2} t = fract(p); ${l2} s = t * t * (3. - 2. * t);
  return mix(mix(glassHash(i), glassHash(i + ${v2}(1., 0.)), s.x), mix(glassHash(i + ${v2}(0., 1.)), glassHash(i + ${v2}(1., 1.)), s.x), s.y);
}
${fn('glassPixel', [['uv', v2], ['place', v3], ['dx', v3], ['dy', v3], ['uvx', v2], ['uvy', v2], ['scale', v2], ['shift', v2], ['lamp', v3], ['sky', wgsl ? 'vec4f' : 'vec4'], ['crop', wgsl ? 'vec4f' : 'vec4']], v3)} {
  ${l3} ray = normalize(place);
  ${m3} face = normalize(cross(dx, dy));
  if (dot(face, ray) > 0.) { face = -face; }
  // The pane's ways across (u) and up (v) in the eye's space, a metre of each, from how u, v and the point run across the picture.
  ${f} det = uvx.x * uvy.y - uvx.y * uvy.x;
  ${f} inv = ${wgsl ? 'select(0., 1. / det, abs(det) > 1e-14)' : '(abs(det) > 1e-14 ? 1. / det : 0.)'};
  ${l3} across = (dx * uvy.y - dy * uvx.y) * inv;
  ${l3} upward = (dy * uvx.x - dx * uvy.x) * inv;
  // Old glass is never quite flat: a slow swell over the pane, a third of a degree, so what it shows wavers a little as it is passed.
  ${l2} swell = ${v2}(sin(uv.x * 2.1 + uv.y * .7) + .6 * sin(uv.y * 3.3 - uv.x * 1.1), sin(uv.y * 1.7 - uv.x * .5) + .6 * sin(uv.x * 3.7 + uv.y * 1.3)) * .0035;
  ${l3} normal = normalize(face + across * swell.x + upward * swell.y);
  ${l3} bounced = reflect(ray, normal);
  // A point on a mirror is where what it reflects is seen: the second drawing at this pixel's own place, moved as far as the swell turns the ray.
  ${l3} seen = reflect(bounced, face);
  ${l2} p = (seen.xy / max(.001, seen.z) * scale + shift - crop.xy) / crop.zw;
  ${f} inside = smoothstep(0., .04, 1. - max(abs(p.x), abs(p.y)));
  ${m3} c = mix(sky.rgb, ${read('p')}, inside);
  // Silvered behind the glass: a little darker and greener than the world (seen through the glass twice), and at a glance the front's own sheen of the sky.
  ${f} grazing = 1. - abs(dot(ray, face));
  c = mix(c * ${v3}(.88, .94, .95), sky.rgb, .04 + .3 * pow(grazing, 5.));
  // Faint marks on it that catch the sun round its own glint; and two soft streaks of sheen that slide over it as the eye moves.
  ${f} smudge = glassNoise(uv * 9.) * glassNoise(uv * 2.3 + 7.);
  ${f} sun = max(dot(bounced, lamp), 0.);
  ${l3} lampColor = mix(${v3}(.65, .76, 1.), ${v3}(1., .89, .67), step(.75, sky.a));
  c += lampColor * sky.a * (3. * pow(sun, 900.) + pow(sun, 40.) * (.05 + .5 * smudge));
  ${f} slide = uv.x + .45 * uv.y + 2.5 * dot(ray, across);
  ${f} a = fract(slide / 3.2) - .5;
  ${f} b = fract(slide / 3.2 + .17) - .5;
  c += ${v3}(.06) * exp(-a * a * 81.) + ${v3}(.04) * exp(-b * b * 484.);
  // Its edge: a bevel a few centimetres in, brighter, and a dark line where the glass goes into the rim.
  ${f} edge = min(min(uv.x - ${n(rim)}, ${n(w - rim)} - uv.x), min(uv.y - ${n(rim)}, ${n(h - rim)} - uv.y));
  c = mix(c, c * 1.25 + .06, .7 * (1. - smoothstep(0., .035, edge)));
  c *= 1. - .5 * (1. - smoothstep(0., .006, edge));
  return clamp(c, ${v3}(0.), ${v3}(1.));
}`;
}
