// 🪨 The bare roof's floor as flagstones (2026-12-05, @jeffrey: "can we make it
// more interesting like voronoi style … so it has no gap … and no regularity so
// its like a stone wall"). Pure: triangles and their corner colours, for
// view.mjs to build once.
//
// Seeds are scattered (a jittered grid, the same every time) over the disc
// *unrolled*: the radius is measured along the floor and up the bowl's bank, so
// stones on the steep lip are as big as on the court instead of squashed. Each
// seed's Voronoi cell is a stone. A stone is a fan from its middle, lighter
// there and darker at its rim, each its own mineral tint: the joints read with no gap
// between stones. Stones on the bank are cut finer so they follow its curve.
import { BOWL_LIP, bowlHeight } from './skate-bowl.mjs';
import { extraRun, PAINT_HALF, stoneScale } from './bowl-surface.mjs';

const hash = (i, k, s) => {
  const v = Math.sin(i * 127.1 + k * 311.7 + s * 74.7) * 43758.5453;
  return v - Math.floor(v);
};

// Keep the part of a convex polygon on the near side of the line half-way from `a` to `b`.
function clip(poly, ax, az, bx, bz) {
  const nx = bx - ax, nz = bz - az, mid = ((ax + bx) * nx + (az + bz) * nz) / 2;
  const out = [];
  for (let i = 0; i < poly.length; i++) {
    const p = poly[i], q = poly[(i + 1) % poly.length];
    const dp = p[0] * nx + p[1] * nz - mid, dq = q[0] * nx + q[1] * nz - mid;
    if (dp <= 0) out.push(p);
    if ((dp < 0) !== (dq < 0) && dp !== dq) {
      const t = dp / (dp - dq);
      out.push([p[0] + (q[0] - p[0]) * t, p[1] + (q[1] - p[1]) * t]);
    }
  }
  return out;
}

const shade = (c, f) => {
  const ch = (sh) => Math.max(0, Math.min(255, Math.round(((c >> sh) & 255) * f)));
  return (ch(16) << 16) | (ch(8) << 8) | ch(0);
};

const palette = [0x9b887b, 0x848d91, 0x948b9b, 0x879281, 0xa49986, 0x8e8881];
const mineral = (i, k) => palette[Math.floor(hash(i, k, 8) * palette.length)];

// The integer band stores the grain direction. The fractional tile repeats
// normally. Undoing the rotation recovers the shared paint coordinates.
const angles = Array.from({length:16}, (_, i) => i * Math.PI / 8);
const grainCos = angles.map(Math.cos), grainSin = angles.map(Math.sin);
// A second, signed band identifies a single playable cell. Keep offsets
// integral so repeat, mineral grain and shared spray coordinates stay put.
export const stoneBand = id => (id % 2 ? -1 : 1) * (1 + (id >> 1));
export function flagstoneGround(u, v, out = [0, 0], at = 0) {
  v -= Math.round(v / 32) * 32;
  const band = Math.round(u / 64);
  const cos = grainCos[band] ?? Math.cos(band * Math.PI / 8);
  const sin = grainSin[band] ?? Math.sin(band * Math.PI / 8);
  const x = (u - band * 64) * 1.7, z = v * 1.7;
  out[at] = cos * x + sin * z;
  out[at + 1] = -sin * x + cos * z;
  return out;
}

export function flagstoneGroundShader(wgsl) {
  const vec = wgsl ? 'vec2f' : 'vec2';
  const decl = wgsl ? 'let' : 'float';
  return (wgsl ? 'fn flagstoneGround(uv: vec2f) -> vec2f' : 'vec2 flagstoneGround(vec2 uv)') + ` {
    ${decl} band = floor(uv.x / 64. + .5);
    ${decl} angle = band * ${Math.PI / 8};
    ${decl} x = (uv.x - band * 64.) * 1.7;
    ${decl} z = (uv.y - floor(uv.y / 32. + .5) * 32.) * 1.7;
    return ${vec}(cos(angle)*x + sin(angle)*z, -sin(angle)*x + cos(angle)*z);
  }`;
}

// A single triangle over the sharp lip bridges the last bank and the
// horizontal coping. Insert their meeting edge at the actual ring. Shared
// edges use identical interpolation along the surface, including the bevel.
const lipRun = BOWL_LIP+extraRun(BOWL_LIP);
const lipY = bowlHeight(BOWL_LIP,0,PAINT_HALF);
// The play surface and the bevel follow exactly the same seam.
export function lipCrossing(a,b,r,s) {
  const start=r+extraRun(r), t=(lipRun-start)/(s+extraRun(s)-start);
  const x=a[0]+(b[0]-a[0])*t, z=a[2]+(b[2]-a[2])*t, k=BOWL_LIP/Math.hypot(x,z);
  return [x*k,z*k,t];
}
function foldLip(vertices, colors, put, panelEdge) {
  const r = vertices.map(([x,,z])=>Math.sqrt(x*x+z*z));
  const outer = r.map(d=>d>BOWL_LIP);
  if (outer[0]===outer[1] && outer[1]===outer[2]) return put(vertices,colors);
  const cut = (i,j) => {
    const a=vertices[i], b=vertices[j];
    const [x,z,t] = lipCrossing(a,b,r[i],r[j]);
    const mix = (x,y) => x+(y-x)*t;
    const dip = n => vertices[n][1]-bowlHeight(r[n],0,PAINT_HALF);
    const point = [x, lipY+mix(dip(i),dip(j)), z];
    const channel = s => Math.round(mix((colors[i]>>s)&255,(colors[j]>>s)&255));
    return [point, channel(16)<<16 | channel(8)<<8 | channel(0)];
  };
  if (panelEdge) {
    // Keep the inset screen planar. Only its shared grout edge can bend.
    if (outer[1]===outer[2]) return put(vertices,colors);
    const [p,ink] = cut(1,2);
    put([vertices[0],vertices[1],p],[colors[0],colors[1],ink]);
    return put([vertices[0],p,vertices[2]],[colors[0],ink,colors[2]]);
  }
  const i = outer[1]===outer[2] ? 0 : outer[2]===outer[0] ? 1 : 2;
  const j = (i+1)%3, k = (i+2)%3;
  const [p,u] = cut(i,j), [q,v] = cut(i,k);
  put([vertices[i],p,q],[colors[i],u,v]);
  put([p,vertices[j],vertices[k]],[u,colors[j],colors[k]]);
  put([p,vertices[k],q],[u,colors[k],v]);
}

// colorAt(i, k) and bankInset address a stone by its stable seed coordinates.
// `half`: the disc's radius. `heightAt(x, z)`: the floor's height there (the bowl). `court`: where the bank begins.
export function flagstones(half, heightAt, { court = half, size = 1.3, stone, colorAt, bankFace, bankInset, socket, onlyCell, song, bowlPaint = false, bevel = true } = {}) {
  const insets = Array.isArray(bankInset) ? bankInset : bankInset ? [bankInset] : [];
  const sockets = Array.isArray(socket) ? socket : socket ? [socket] : [];
  // The floor's profile, unrolled: the distance along it (s) for each radius (r), and back.
  const N = 400, rs = [], ss = [];
  let s = 0, py = heightAt(0, 0);
  for (let i = 0; i <= N; i++) {
    const r = (i / N) * half, y = heightAt(r, 0);
    if (i) s += Math.hypot(half / N, y - py);
    rs.push(r); ss.push(s); py = y;
  }
  const most = s;
  const rOf = (d) => {
    if (d >= most) return half;
    let lo = 0, hi = N;
    while (hi - lo > 1) { const m = (lo + hi) >> 1; if (ss[m] <= d) lo = m; else hi = m; }
    const t = (d - ss[lo]) / Math.max(1e-9, ss[hi] - ss[lo]);
    return rs[lo] + (rs[hi] - rs[lo]) * t;
  };
  const place = (u, v) => {
    const d = Math.min(Math.hypot(u, v), most), a = Math.atan2(u, v), r = rOf(d);
    const x = Math.sin(a) * r, z = Math.cos(a) * r;
    return [x, heightAt(x, z), z];
  };
  // Seeds: a jittered grid over the unrolled disc, and a ring of them just past its edge so the edge stones end at the rim.
  const seeds = [], cells = new Map(), n = Math.ceil(most / size) + 2;
  for (let i = -n; i <= n; i++) for (let k = -n; k <= n; k++) {
    const u = (i + .15 + .7 * hash(i, k, 1)) * size, v = (k + .15 + .7 * hash(i, k, 2)) * size;
    if (Math.hypot(u, v) > most + size * 1.5) continue;
    // Reserve the moving stones. Their neighbours share the same bisectors.
    if (sockets.some(p => Math.hypot(u-p.u,v-p.v) < p.spacing)) continue;
    const seed = { u, v, i, k };
    seeds.push(seed);
    cells.set(`${i},${k}`, seed);
  }
  for (const socket of sockets) {
    const seed = {u:socket.u, v:socket.v, i:Math.floor(socket.u/size), k:Math.floor(socket.v/size), socket};
    seeds.push(seed);
    cells.set([seed.i,seed.k].join(','), seed);
  }
  // The rim as a many-sided polygon, to clip the outer stones to.
  const SIDES = 96, rim = Array.from({ length: SIDES }, (_, j) => {
    const a = (j / SIDES) * 2 * Math.PI;
    return [Math.sin(a) * most, Math.cos(a) * most];
  });
  // At the polygonal edge the last clipped sliver can be thinner than
  // a millimetre. Taper the groove into the walk instead of folding an
  // entire 25 mm drop into less than one pixel.
  const rimInside = half*Math.cos(Math.PI/SIDES);
  const triangles = [];
  // Group adjacent stones in radial strips. A view from the court
  // leaves a long contiguous stretch of the bank behind the camera.
  if (court < half) {
    const sector = p => Math.floor(Math.atan2(p.u, p.v) * 12 / Math.PI);
    seeds.sort((a, b) => sector(a) - sector(b) || (a.u*a.u + a.v*a.v) - (b.u*b.u + b.v*b.v));
  }
  let cell = 0;
  for (const seed of seeds) {
    if (onlyCell && onlyCell !== seed.socket && (onlyCell.i !== seed.i || onlyCell.k !== seed.k)) continue;
    const range = sockets.some(p => Math.hypot(seed.u-p.u,seed.v-p.v) < 6) ? 4 : 2;
    const R = size * 2.2;
    let poly = [[seed.u - R, seed.v - R], [seed.u - R, seed.v + R], [seed.u + R, seed.v + R], [seed.u + R, seed.v - R]];
    for (let di = -range; di <= range && poly.length; di++) for (let dk = -range; dk <= range && poly.length; dk++) {
      const o = cells.get(`${seed.i + di},${seed.k + dk}`);
      if (o && o !== seed) poly = clip(poly, seed.u, seed.v, o.u, o.v);
    }
    if (Math.hypot(seed.u, seed.v) > most - size * 2.5)
      for (let j = 0; j < SIDES && poly.length; j++) {
        const p = rim[j], q = rim[(j + 1) % SIDES];
        // (the inside of the rim's edge p→q: clip against the line through it, keeping the middle's side)
        const mx = (p[0] + q[0]) / 2, mz = (p[1] + q[1]) / 2;
        poly = clip(poly, 0, 0, mx * 2, mz * 2);
      }
    if (poly.length < 3) continue;
    let cu = 0, cv = 0;
    for (const p of poly) { cu += p[0]; cv += p[1]; }
    cu /= poly.length; cv /= poly.length;
    // Corners in the order the floor turns (as view.mjs's rings were): by angle about the stone's middle.
    poly.sort((p, q) => Math.atan2(p[0] - cu, p[1] - cv) - Math.atan2(q[0] - cu, q[1] - cv));
    const onBank = rOf(Math.hypot(cu, cv)) > court - size;
    const offset = song ? 32*stoneBand(cell) : 0;
    if (song) song.capture(cell++,cu,cv,poly,place,onBank);
    if (seed.socket) {
      const socket = seed.socket;
      // Match the split grout edges of adjacent bank stones.
      if (socket.capture) {
        const edge = poly.flatMap(([u,v],i) => {
          const [x,z] = poly[(i+1)%poly.length];
          return [place(u,v),place((u+x)/2,(v+z)/2)];
        });
        for (const vertex of edge) vertex[1] -= .025;
        socket.capture(place(seed.u,seed.v),edge);
      }
      continue;
    }
    const f = .84 + .26 * hash(seed.i, seed.k, 3), warm = .97 + .06 * hash(seed.i, seed.k, 4);
    const panel = insets.find(p => seed.i === p.i && seed.k === p.k) ?? null;
    const base = shade(panel?.color ?? colorAt?.(seed.i, seed.k) ?? stone ?? mineral(seed.i, seed.k), f), middle = shade(base, 1.025), edge = shade(base, .72);
    const tinted = (c) => { const r = Math.min(255, Math.round(((c >> 16) & 255) * warm)); return (r << 16) | (c & 0xffff); };
    const mid = tinted(middle), rimInk = tinted(edge), face = tinted(base);
    const band = Math.floor(16 * hash(seed.i, seed.k, 5));
    const cos = grainCos[band], sin = grainSin[band];
    const center = [cu, cv];
    const joint = new Set(poly);
    const push = (vertices, colors) => {
      // Stretch the map at the corners so interpolation follows the actual
      // face, including triangles that straddle two different bank grades.
      const uv = vertices.map(([x,y,z]) => {
        const k = bowlPaint ? stoneScale(Math.hypot(x,z),y) : 1;
        return [band * 64 + (cos*x - sin*z)*k/1.7, offset + (sin*x + cos*z)*k/1.7];
      });
      triangles.push([...vertices, colors, uv]);
    };
    const emit = (a, b, c, colors) => {
      const vertices = [a,b,c].map(point => {
        const vertex = place(...point);
        if (joint.has(point)) {
          const depth = bowlPaint ? Math.max(0,(rimInside-Math.hypot(vertex[0],vertex[2]))*.04) : .025;
          vertex[1] -= Math.min(.025,depth);
        }
        else if (panel) {
          // Plane only the inner face. The bevel still joins the original grout.
          const [nx,ny,nz] = panel.normal;
          const d = panel.depth - (vertex[0]-panel.x)*nx - (vertex[1]-panel.y)*ny - (vertex[2]-panel.z)*nz;
          for (let axis=0; axis<3; axis++) vertex[axis] += d*panel.normal[axis];
        }
        return vertex;
      });
      const put = (face, inks) => {
        push(face, inks);
        if (bankFace && onBank && a===center) bankFace(...face, panel, vertices[0], inks);
      };
      if (bowlPaint && onBank && (!panel || (joint.has(b) && joint.has(c))))
        foldLip(vertices,colors,put,!!panel);
      else put(vertices,colors);
    };
    for (let j = 0; j < poly.length; j++) {
      const p = poly[j], q = poly[(j + 1) % poly.length];
      // At mirror resolution a bevel is smaller than a pixel. Keep the
      // same cells, grain and colours with one triangle per edge.
      if (!bevel) {
        emit(center, p, q, [mid, face, face]);
        continue;
      }
      // A narrow worn arris separates flush stones. The broad face stays level.
      const inset = ([u, v]) => [u + (cu - u) * .075, v + (cv - v) * .075];
      const ip = inset(p), iq = inset(q);
      if (onBank) {
        // Split the edge on curved sections so adjacent stones meet on the bank.
        const edgeMid = [(p[0] + q[0]) / 2, (p[1] + q[1]) / 2];
        const innerMid = inset(edgeMid);
        joint.add(edgeMid);
        emit(center, ip, innerMid, [mid, face, face]);
        emit(center, innerMid, iq, [mid, face, face]);
        emit(ip, p, edgeMid, [face, rimInk, rimInk]);
        emit(ip, edgeMid, innerMid, [face, rimInk, face]);
        emit(innerMid, edgeMid, q, [face, rimInk, rimInk]);
        emit(innerMid, q, iq, [face, rimInk, face]);
      } else {
        emit(center, ip, iq, [mid, face, face]);
        emit(ip, p, q, [face, rimInk, rimInk]);
        emit(ip, q, iq, [face, rimInk, face]);
      }
    }
  }
  return triangles;
}

// 🤸 The same stones with a round hole cut in them (the bowl's sunk mat, trampoline.mjs BOWL_TRAMPOLINE): what of each triangle is outside the circle (x, z, r), its colours and its texture carried across the cut. The circle is `sides` straight cuts, as the mat's pad is drawn.
export function holed(triangles, x, z, r, sides = 40) {
  const cuts = Array.from({ length: sides }, (_, i) => { const a = (i + .5) * 2 * Math.PI / sides; return [Math.sin(a), Math.cos(a), r * Math.cos(Math.PI / sides)]; });
  const mix = (p, q, t) => p.map((v, i) => v + (q[i] - v) * t);
  // (a corner here is [x, y, z, r, g, b, u, v]; `keep` is the side of the cut kept, 1 outside it)
  const split = (poly, [nx, nz, d], keep) => {
    const out = [];
    for (let i = 0; i < poly.length; i++) {
      const p = poly[i], q = poly[(i + 1) % poly.length];
      const dp = keep * ((p[0] - x) * nx + (p[2] - z) * nz - d), dq = keep * ((q[0] - x) * nx + (q[2] - z) * nz - d);
      if (dp >= 0) out.push(p);
      if ((dp < 0) !== (dq < 0)) out.push(mix(p, q, dp / (dp - dq)));
    }
    return out;
  };
  const made = [];
  for (const stone of triangles) {
    const [a, b, c, colors, uv] = stone;
    if ([a, b, c].every((p) => Math.hypot(p[0] - x, p[2] - z) >= r + 3)) { made.push(stone); continue; } // (far from the hole)
    let rest = [a, b, c].map((p, i) => [...p, colors[i] >> 16 & 255, colors[i] >> 8 & 255, colors[i] & 255, ...uv[i]]);
    for (const cut of cuts) {
      const outside = split(rest, cut, 1);
      for (let i = 2; i < outside.length; i++) {
        const fan = [outside[0], outside[i - 1], outside[i]];
        made.push([...fan.map((p) => p.slice(0, 3)), fan.map((p) => Math.round(p[3]) << 16 | Math.round(p[4]) << 8 | Math.round(p[5])), fan.map((p) => p.slice(6))]);
      }
      rest = split(rest, cut, -1);
      if (rest.length < 3) break;
    }
  }
  return made;
}
