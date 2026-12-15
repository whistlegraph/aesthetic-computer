// 🛤️ The bowl's walkway (2026-12-06, @jeffrey: "can we put items now in little
// pads on the edge of the bowl / in a sort of walk way around bowl edge / with
// handrail / so they are more like powerup spots / and that way you can skate
// and play in the bowl without grabbing power ups unnecessarily or running
// over them"): a deck all round the outside of the lip, level with the coping,
// a handrail on its outer side, and a low pad on it for each thing the bare
// roof lends. One module says where it all is: the solids bodies meet
// (world.mjs roofBoxes), where each thing lies (object-store.mjs) and what is
// drawn (view.mjs buildArena).
import { TOWER_TRAMPOLINE } from './trampoline.mjs';
import { flagstones } from './flagstones.mjs';
import { bowlHeight, BOWL_SIDES, BOWL_COURT } from './skate-bowl.mjs';

const half = TOWER_TRAMPOLINE.half; // (world.mjs STAGE_HALF: the round roof's radius)
// `railAt`: the rail's circle, a hand in from the deck's edge. `cells` and `posts`: how many boxes the deck and the rail are (a ring cannot be one box).
export const WALK = Object.freeze({ inner: half, outer: half + 2.4, y: bowlHeight(half, 0, half), thick: .22, rail: 1, railAt: half + 2.15, cells: 192, posts: 256 });
// The controls sit just ahead of a whole east-bank stone. Keep the same
// plane for pointing, the speaker, and the image under them.
const panelWidth = .78, yaw = 87.4, pitch = 16;
const a = yaw*Math.PI/180, tilt = pitch*Math.PI/180;
const along = d => ({ x:13.333 - d*Math.cos(a), y:3.12, z:.62 + d*Math.sin(a) });
export const POOL_SPEAKER = Object.freeze(along(panelWidth/2));
export const POOL_INSET = Object.freeze({ i:11, k:0, ...along(0), depth:.012,
  across:[Math.cos(a), 0, -Math.sin(a)],
  up:[Math.sin(a)*Math.sin(tilt), Math.cos(tilt), Math.cos(a)*Math.sin(tilt)],
  normal:[Math.sin(a)*Math.cos(tilt), -Math.sin(tilt), Math.cos(a)*Math.cos(tilt)] });
// One atlas covers the whole inset. The same outline drives the controls,
// pointer mask and the mesh, including the split edges along the bank.
const origin = along(.06);
const [ux,uy,uz] = POOL_INSET.up;
export const POOL_PANEL = Object.freeze({
  x:origin.x-.12*ux, y:origin.y-.12*uy, z:origin.z-.12*uz, yaw,pitch,
  w:1.66, h:1.66, cols:256, rows:256, contains:poolContains,
});
function panelUV(p) {
  const {x,y,z,w,h} = POOL_PANEL;
  const dot = axis => (p[0]-x)*axis[0]+(p[1]-y)*axis[1]+(p[2]-z)*axis[2];
  return [.5-dot(POOL_INSET.across)/w,.5-dot(POOL_INSET.up)/h];
}
let spans;
export function poolSpan(y) {
  if (!spans) {
    const edges = [];
    flagstones(half,(x,z)=>bowlHeight(x,z,half), {
      court:BOWL_COURT, onlyCell:POOL_INSET, bankInset:POOL_INSET,
      bankFace(_,b,c) { edges.push([panelUV(b),panelUV(c)]); },
    });
    spans = Array.from({length:256},(_,row) => {
      const t = (row+.5)/256, xs = [];
      for (const [[a,b],[c,d]] of edges)
        if ((b>t)!==(d>t)) xs.push(256*(a+(c-a)*(t-b)/(d-b)));
      return xs.length ? [Math.ceil(Math.min(...xs)),Math.floor(Math.max(...xs))] : [0,0];
    });
  }
  return spans[Math.floor(y)];
}
function poolContains(x,y) {
  const span = poolSpan(y);
  return !!span && x >= span[0] && x < span[1];
}
// (A pad's middle is further from the coping than a body reaches to take a thing, hitboxes.mjs PICKUP: nothing is taken from the bowl.)
export const PAD = Object.freeze({ radius: half + 1.2, half: .45, height: .12 });
// What lies on the pads, one each, evenly round the ring from the north: a new name here is a new pad.
export const PAD_ITEMS = Object.freeze([]);
const TURN = Math.PI * 2, mm = n => Math.round(n * 1000) / 1000;
// The angle is the rim's own (view.mjs buildArena): 0 north (+z), a quarter turn east.
const at = (angle, r) => [Math.sin(angle) * r, Math.cos(angle) * r];
export const PADS = Object.freeze(PAD_ITEMS.map((id, k) => {
  const angle = k * TURN / PAD_ITEMS.length, [x, z] = at(angle, PAD.radius);
  return Object.freeze({ id, angle, x: mm(x), z: mm(z), y: WALK.y + PAD.height });
}));
// A house thing set on its pad (`shelf` is the height it rests at and comes back to, match.mjs).
export const onPad = o => {
  const pad = PADS.find(p => p.id === o.id);
  return pad ? { ...o, x: pad.x, z: pad.z, shelf: pad.y } : o;
};
// The top a loose thing comes to rest on at (x, z): a pad, the deck, or nothing.
export function walkTop(x, z) {
  const r = Math.hypot(x, z);
  if (r < WALK.inner || r > WALK.outer) return null;
  return PADS.some(p => Math.abs(x - p.x) <= PAD.half && Math.abs(z - p.z) <= PAD.half) ? WALK.y + PAD.height : WALK.y;
}

let solids;
export function walkBoxes() {
  if (solids) return solids;
  const { inner, outer, y, thick, rail, railAt, cells, posts } = WALK, list = [];
  const box = (walk, xMin, xMax, yMin, yMax, zMin, zMax, flags) => list.push({ type: 'box', xMin, xMax, yMin, yMax, zMin, zMax, walk, ...flags });
  // The deck: each cell the square round a slice of the ring. It laps a hand in over the coping, which is as high,
  // and stops short of the drawn edge, so that no square's corner is a floor out past the rail.
  for (let k = 0; k < cells; k++) {
    const xs = [], zs = [];
    for (const a of [k, k + 1]) for (const r of [inner - .1, outer - .2]) { const [x, z] = at(a * TURN / cells, r); xs.push(x); zs.push(z); }
    box('deck', Math.min(...xs), Math.max(...xs), y - thick, y, Math.min(...zs), Math.max(...zs), { platform: true });
  }
  // The rail: square posts shoulder to shoulder on its circle (the tower office's wall is made so). They are what a
  // round, a bike or a head meets. A body on foot or on a board meets the circle itself (railStop).
  const side = railAt * Math.sin(Math.PI / posts) + .02;
  for (let k = 0; k < posts; k++) {
    const [x, z] = at((k + .5) * TURN / posts, railAt);
    box('rail', x - side, x + side, y, y + rail, z - side, z + side);
  }
  // A pad is stepped up on to, like a stair's tread.
  for (const p of PADS) box('pad', p.x - PAD.half, p.x + PAD.half, y, p.y, p.z - PAD.half, p.z + PAD.half, { stair: true });
  return (solids = list);
}

// A body whose height is the rail's does not cross its circle, from either side: it is put back a body's `radius`
// short of it and keeps what speed it had along it (squares in a ring snag a body pressed against them).
export function railStop(before, next, feet, radius) {
  if (feet > WALK.y + WALK.rail || next.y < WALK.y) return;
  const r = Math.hypot(next.x, next.z);
  if (Math.abs(r - WALK.railAt) >= radius || !r) return;
  const inside = Math.hypot(before.x, before.z) <= WALK.railAt, limit = WALK.railAt + (inside ? -radius : radius);
  const ux = next.x / r, uz = next.z / r, out = next.vx * ux + next.vz * uz;
  next.x = ux * limit; next.z = uz * limit;
  if (inside ? out > 0 : out < 0) { next.vx -= out * ux; next.vz -= out * uz; }
}

// Drawn with a model's own `quad` and `tri` (paint.mjs): the deck in the rim's
// stone, brackets under it, the rail in the coping's chrome, a lit drum a pad.
const PAD_INKS = [0xffe066, 0x65f8f9, 0xff7a1a, 0xff78c8, 0x8ef07a];
export function drawWalk({ quad, tri }, { stone, deck, metal, tint, handrail = true }) {
  const { inner, outer, y, thick } = WALK, sides = BOWL_SIDES, low = y - thick;
  // Zero rotation in flagstoneGround recovers world coordinates for paint.
  const paved = corners => ({ texture: deck, uv: corners.map(([x, , z]) => [x / 1.7, z / 1.7]) });
  for (let k = 0; k < sides; k++) {
    const a = k * TURN / sides, b = (k + 1) * TURN / sides, lit = .72 + .28 * Math.cos((k + .5) * TURN / sides - 2.4);
    const [ix0, iz0] = at(a, inner), [ix1, iz1] = at(b, inner), [ox0, oz0] = at(a, outer), [ox1, oz1] = at(b, outer);
    const top = [[ix0, y, iz0], [ox0, y, oz0], [ox1, y, oz1], [ix1, y, iz1]];
    quad(...top, 0xa9a59c, paved(top));
    quad([ix0, low, iz0], [ix1, low, iz1], [ox1, low, oz1], [ox0, low, oz0], 0x4c4a47);
    quad([ox0, low, oz0], [ox1, low, oz1], [ox1, y, oz1], [ox0, y, oz0], tint(0x827e77, lit), { texture: stone, uv: [[k / 3, 0], [(k + 1) / 3, 0], [(k + 1) / 3, .07], [k / 3, .07]] });
    if (k % 4 === 0) tri([ix0, low, iz0], [ox0 * .985, low, oz0 * .985], [ix0, low - 1.3, iz0], tint(0x5d5a56, lit));
  }
  if (handrail) drawHandrail(quad, metal, tint);
  PADS.forEach((p, n) => {
    const ink = PAD_INKS[n % PAD_INKS.length], facets = 12, R = PAD.half + .07, lip = p.y + .004;
    const ring = (k, radius) => [p.x + Math.sin(k * TURN / facets) * radius, p.z + Math.cos(k * TURN / facets) * radius];
    for (let k = 0; k < facets; k++) {
      const [x0, z0] = ring(k, R), [x1, z1] = ring(k + 1, R), [a0, c0] = ring(k, R * .72), [a1, c1] = ring(k + 1, R * .72);
      quad([x0, y, z0], [x1, y, z1], [x1, lip, z1], [x0, lip, z0], tint(0x2b2e36, .7 + .3 * Math.cos(k * TURN / facets - 2.4)));
      quad([a0, lip, c0], [x0, lip, z0], [x1, lip, z1], [a1, lip, c1], 0x30343d);
      tri([p.x, lip, p.z], [a0, lip, c0], [a1, lip, c1], [0xffffff, ink, ink]);
    }
  });
}

// Keep the section at a joint identical for both adjacent spans. A single
// upright sheet disappears from above, even when the lens can resolve it.
const SPANS = 64;
function drawHandrail(quad, metal, tint, joints) {
  const {y,railAt,rail} = WALK;
  const top = y + rail - .035;
  const knots = Array.from({length:SPANS}, (_,k) => {
    const a = k*TURN/SPANS, x = Math.sin(a), z = Math.cos(a);
    const cx = railAt*x, cz = railAt*z, points = [];
    if (joints) joints.push({x:cx,z:cz,points});
    const point = (height,half,r,h,t=0) => {
      const dx = r*x+t*z, dz = r*z-t*x;
      const xyz = [cx+half*dx,height+half*h,cz+half*dz];
      if (joints) points.push({xyz,height,half,dx,dy:h,dz});
      return xyz;
    };
    const bar = (h,w) => [point(h,w,-1,1),point(h,w,1,1),point(h,w,1,-1),point(h,w,-1,-1)];
    const post = h => [point(h,.035,-1,0,-1),point(h,.035,-1,0,1),point(h,.035,1,0,1),point(h,.035,1,0,-1)];
    return {cap:bar(top,.035),mid:bar(y+.525,.025),foot:post(y),head:post(top)};
  });
  const wear = {texture:metal,uv:[[0,0],[.5,0],[.5,.2],[0,.2]]};
  const tube = (from,to,shades) => {
    for (let side=0;side<4;side++) {
      const next = (side+1)%4;
      quad(from[side],to[side],to[next],from[next],tint(0xd9ebff,shades[side]),wear);
    }
  };
  for (let k=0;k<SPANS;k++) {
    const a = knots[k], b = knots[(k+1)%SPANS];
    tube(a.cap,b.cap,[.88,.42,.24,.32]);
    tube(a.mid,b.mid,[.7,.38,.2,.28]);
    tube(a.foot,a.head,[.48,.68,.41,.58]);
  }
}

// Grow the whole section before projection. Changing triangles individually
// tears the silhouette along their shared diagonal. Keep the two bars
// separate even where the projected gap itself is smaller than a pixel.
export function handrailMesh(model, metal, tint) {
  const joints = [], corners = [];
  const mesh = model(({quad})=>drawHandrail((a,b,c,d,ink,wear)=>{
    corners.push(a,b,c,a,c,d); // paint.mjs splits a quad on a–c.
    quad(a,b,c,d,ink,wear);
  },metal,tint,joints));
  return (eye,forward,pixel) => {
    for (const j of joints) {
      const depth = (j.x-eye.x)*forward[0]+(WALK.y+.5-eye.y)*forward[1]+(j.z-eye.z)*forward[2];
      const radius = Math.min(.16,depth*pixel*.5);
      for (const p of j.points) {
        const w = Math.max(p.half,radius);
        p.xyz[0] = j.x + p.dx*w;
        p.xyz[1] = p.height + p.dy*w;
        p.xyz[2] = j.z + p.dz*w;
      }
    }
    for (let i=0;i<corners.length;i++) {
      const p = corners[i];
      mesh[i*6] = p[0];
      mesh[i*6+1] = p[1];
      mesh[i*6+2] = p[2];
    }
    return mesh;
  };
}

// Receive the inner triangles used by bankGlass. Select by centre so a
// picture never cuts through a stone, and leave the bevels unpainted.
export function poolFaces() {
  const gallery = [], radio = [];
  function face(a,b,c,panel) {
    if (panel === POOL_INSET) radio.push([a,b,c]);
    else if (a[2] < -11 && Math.abs(a[0]) <= 2.2 && a[1] >= .6 && a[1] <= 3.5)
      gallery.push([a,b,c]);
  }
  // A single undistorted 4:3 picture covers every selected corner.
  // Leave half a texel at the extremes so sampling cannot wrap the far edge.
  function project(triangles, xy) {
    const corners = triangles.flat().map(xy);
    const xs = corners.map(p => p[0]), ys = corners.map(p => p[1]);
    const left = Math.min(...xs), right = Math.max(...xs);
    const bottom = Math.min(...ys), top = Math.max(...ys);
    const cols = 208, rows = 156;
    const pitch = Math.max((right-left)/(cols-1),(top-bottom)/(rows-1));
    return p => {
      const [x,y] = xy(p);
      return [.5+(x-(left+right)/2)/(cols*pitch), .5-(y-(top+bottom)/2)/(rows*pitch)];
    };
  }
  function mural(tri, texture) {
    const uv = project(gallery, ([x,y]) => [x,y]);
    for (const corners of gallery) {
      const points = corners.map(([x,y,z]) => [x,y+.007,z+.012]);
      tri(...points,0xffffff,{texture,uv:corners.map(uv)});
    }
  }
  function dial(tri, texture) {
    const {normal} = POOL_INSET;
    for (const corners of radio) {
      const points = corners.map(p => p.map((v,i) => v-POOL_INSET.depth/2*normal[i]));
      tri(...points,0xffffff,{texture,uv:corners.map(panelUV)});
    }
  }
  return {face,mural,dial};
}

// Rectangular stencils, including the west-bank sign, also cover bevels.
export function drawBankArt(stones, tri, texture) {
  const half = 2.4, low = .3, high = 3.9;
  function clip(poly, axis, limit, sign) {
    const out = [];
    let prev = poly.at(-1);
    for (const p of poly) {
      const inside = sign * (p[axis] - limit) >= 0;
      if (inside !== (sign * (prev[axis] - limit) >= 0)) {
        const t = (limit-prev[axis]) / (p[axis]-prev[axis]);
        out.push(prev.map((x,i) => x + (p[i]-x)*t));
      }
      if (inside) out.push(p);
      prev = p;
    }
    return out;
  }
  for (const [a,b,c] of stones) {
    if (a[2] > -9 || Math.abs(a[0]) > half + 2) continue;
    let poly = clip([a,b,c], 0, -half, 1);
    poly = clip(poly, 0, half, -1);
    poly = clip(poly, 1, low, 1);
    poly = clip(poly, 1, high, -1);
    if (poly.length < 3) continue;
    const face = poly.map(([x,y,z]) => [x,y+.007,z+.012]);
    const uv = poly.map(([x,y]) => [.5+x/(half*2), (high-y)/(high-low)]);
    for (let i=1; i<poly.length-1; i++)
      tri(face[0],face[i],face[i+1],0xffffff,{texture,uv:[uv[0],uv[i],uv[i+1]]});
  }
}
