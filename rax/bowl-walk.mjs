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
import { panelAxes } from './panel.mjs';
import { flagstones } from './flagstones.mjs';
import { RIM_SCALE } from './bowl-surface.mjs';
import { bowlHeight, BOWL_SIDES, BOWL_COURT } from './skate-bowl.mjs';

const half = TOWER_TRAMPOLINE.half; // (world.mjs STAGE_HALF: the round roof's radius)
// `railAt`: the rail's circle, a hand in from the deck's edge. `cells` and `posts`: how many boxes the deck and the rail are (a ring cannot be one box).
export const WALK = Object.freeze({ inner: half, outer: half + 2.4, y: bowlHeight(half, 0, half), thick: .22, rail: 1, railAt: half + 2.15, cells: 192, posts: 256 });
// One plane per stone. The inner triangles, texture and pointer all follow
// the same split edges. Leave the original bevel and grout around each game.
function stoneScreen(i, k, at, yaw, pitch, width, right = 0, rise = 0) {
  const {across, up, through:normal} = panelAxes({yaw,pitch});
  const inset = Object.freeze({i,k,...at,depth:.012,across,up,normal});
  const [x,y,z] = [at.x,at.y,at.z].map((n,j) => n - right*across[j] + rise*up[j]);
  const cols = 256, rows = 256;
  const uv = p => {
    const dot = axis => (p[0]-x)*axis[0]+(p[1]-y)*axis[1]+(p[2]-z)*axis[2];
    return [.5-dot(across)/width,.5-dot(up)/width];
  };
  let spans;
  function span(y) {
    if (!spans) {
      const edges = [];
      flagstones(half,(x,z)=>bowlHeight(x,z,half), {
        court:BOWL_COURT, onlyCell:inset, bankInset:inset,
        bankFace(_,b,c) { edges.push([uv(b),uv(c)]); },
      });
      spans = Array.from({length:rows},(_,row) => {
        const t = (row+.5)/rows, xs = [];
        for (const [[a,b],[c,d]] of edges)
          if ((b>t)!==(d>t)) xs.push(cols*(a+(c-a)*(t-b)/(d-b)));
        return xs.length ? [Math.ceil(Math.min(...xs)),Math.floor(Math.max(...xs))] : [0,0];
      });
    }
    return spans[Math.floor(y)];
  }
  function contains(x,y) {
    const bounds = span(y);
    return !!bounds && x >= bounds[0] && x < bounds[1];
  }
  const panel = Object.freeze({x,y,z,yaw,pitch,w:width,h:width,cols,rows,contains,span});
  return {inset,panel,uv,span};
}
const radio = stoneScreen(11,0,{x:13.333,y:3.12,z:.62},87.4,16,1.66,.06,-.12);
export const {inset:POOL_INSET, panel:POOL_PANEL, span:poolSpan} = radio;
export const BANK_INSETS = Object.freeze([POOL_INSET]);
// A pale inlay between two dark cuts stays legible in either sun or shade.
// Rings take the total extra width and the depth behind the glass, in metres.
export const STONE_TRIM = .16, STONE_INLAY = .051;
export function stoneTrim(quad, ring, depth, distant = false) {
  // Let the inlay take one more sample from the glass at a distance.
  // The outer silhouette and its seam with the wall stay put.
  const inner = distant ? -.112 : 0;
  let inside = ring(inner,distant ? -.004 : 0);
  function band(size,z,ink) {
    const outside = ring(size,z);
    for (let i=0; i<inside.length; i++) {
      const j = (i+1)%inside.length;
      quad(inside[i],inside[j],outside[j],outside[i],ink);
    }
    inside = outside;
  }
  band(inner+.028,-.008,0x181623);
  band(.028+2*STONE_INLAY,-.008,0xfff0bf);
  band(STONE_TRIM,.003,0x272332);
  if (depth) band(STONE_TRIM,depth,0x494551);
}
// One square of glass on the southwest bank, with room for a button
// on each side. Drivers, other cartridges and spectators share the plane.
const yaw = -152.3, angle = yaw*Math.PI/180, width = 1.12, cut = 14;
const spans = Array.from({length:256},(_,y)=>{
  const edge = Math.max(0,cut-y,y-256+cut);
  return [edge,256-edge];
});
export const OSKIE_PANEL = Object.freeze({
  x:13.39*Math.sin(angle), y:3.35, z:13.39*Math.cos(angle), yaw, pitch:13.6,
  w:width, h:width, fw:width*352/256, fh:width+STONE_TRIM, cols:256, rows:256, cut,
  span:y=>spans[Math.floor(y)],
  contains(x,y) {
    const bounds=spans[Math.floor(y)];
    return !!bounds && x>=bounds[0] && x<bounds[1];
  },
});
export const POOL_SPEAKER = Object.freeze({
  x:POOL_INSET.x-.39*POOL_INSET.across[0], y:POOL_INSET.y, z:POOL_INSET.z-.39*POOL_INSET.across[2],
});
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
  // Continue the coping at the same pixel pitch across the deck.
  const paved = corners => ({ texture: deck, uv: corners.map(([x, , z]) => [x*RIM_SCALE/1.7, z*RIM_SCALE/1.7]) });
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
  const gallery = [], faces = new Map(BANK_INSETS.map(inset => [inset, []]));
  function face(a,b,c,panel,inks) {
    if (faces.has(panel)) faces.get(panel).push({corners:[a,b,c], inks});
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
  const glass = ({inset,uv}) => (tri, texture, ambient=false) => {
    for (const {corners,inks} of faces.get(inset)) {
      const points = corners.map(p => p.map((v,i) => v-inset.depth/2*inset.normal[i]));
      tri(...points,ambient ? inks : 0xffffff,{texture,uv:corners.map(uv)});
    }
  };
  // Follow the actual split edges of the dial, just inside the bevel.
  const dialRing=(size,z,scale=1)=>faces.get(POOL_INSET).map(({corners:[a,b]})=>{
    const {normal,depth}=POOL_INSET;
    const t=scale*(STONE_TRIM-size)/(2*Math.hypot(a[0]-b[0],a[1]-b[1],a[2]-b[2]));
    return b.map((n,i)=>n+(a[i]-n)*t+(z-depth/2-.009)*normal[i]);
  });
  function dialRim(quad,distant,controls=false) {
    // The station title and side rails use all but four texels of the dial.
    const scale=controls ? 4*POOL_PANEL.w/POOL_PANEL.cols / (STONE_TRIM/2) : 1;
    stoneTrim(quad,(size,z)=>dialRing(size,z,scale),0,distant);
  }
  return {face,mural,dial:glass(radio),dialRim,dialRing};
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
