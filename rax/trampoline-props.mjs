import { model, smallWidth, tint } from './paint.mjs';
import {
  TRAMPOLINE,
  TOWER_TRAMPOLINE,
  BOWL_TRAMPOLINE,
  TRAMPOLINE_TIMING,
  TRAMPOLINE_STEPS,
  TRAMPOLINE_POSTS,
  trampolineHeight,
  clothSample,
  clothHeights,
  sampledHeight,
} from './trampoline.mjs';
import { setSkin, skinOf, SKIN_FLOATS } from './skin.mjs';
import { TRAMP_BOWL, TRAMP_HULL } from './tramp-bowl.mjs';
import { bowlHeight, bowlRings } from './skate-bowl.mjs';

const { x, z, half, height, size } = TRAMPOLINE;
const rim = half + 0.22;
const steel = 0x80969f,
  foot = 0x364952,
  vinyl = 0xcd593d;

// An inward-facing speaker on the far rim, with a lamp visible from above.
export const matSpeakers = [0xe65b4c, 0x80fcd1].map(lamp => model(({ box }) => {
  box(0, 0, 0, .46, .64, .25, 0x23303b, 0x10171e, foot);
  box(0, -.06, .13, .38, .38, .025, 0x10171e);
  for (let i = -3; i <= 3; i++)
    box(0, -.06 + i * .046, .149, .34 - .014 * i * i, .017, .012, steel);
  box(0, .214, .13, .22, .09, .025, 0x10171e);
  box(0, .31, .117, .24, .044, .05, lamp, lamp, lamp);
}));

// The shadow system projects this footprint from the sprung surface to the actual roof.
export const trampolineShadow = model(({ box }) => box(0, height - 0.05, 0, 2 * half, 0.1, 2 * half, 0));
const chassis = model(({ box, quad }) => {
  for (const sign of [-1, 1]) {
    // Galvanized rails with short protective pads and openings at each spring.
    box(0, height - 0.12, sign * rim, 2 * rim + 0.11, 0.12, 0.11, steel, foot);
    box(sign * rim, height - 0.12, 0, 0.11, 0.12, 2 * rim - 0.1, steel, foot);
    for (let i = -2; i <= 2; i++) {
      const at = i * rim * 0.4;
      box(at, height + 0.004, sign * rim, rim * 0.36, 0.12, 0.16, vinyl, 0x933a30, 0xeb7850);
      box(sign * rim, height + 0.004, at, 0.16, 0.12, rim * 0.36, vinyl, 0x933a30, 0xeb7850);
    }
  }
  // Steps and legs use their collision faces; the space underneath stays open.
  for (const b of [...TRAMPOLINE_POSTS, ...TRAMPOLINE_STEPS]) {
    const w = b.xMax - b.xMin,
      h = b.yMax - b.yMin,
      d = b.zMax - b.zMin;
    const cx = (b.xMin + b.xMax) / 2 - x,
      cz = (b.zMin + b.zMax) / 2 - z;
    const step = b.fixture === 'trampolineStep';
    box(cx, (b.yMin + b.yMax) / 2, cz, w, h, d, step ? 0x667d87 : steel, foot, step ? 0x9eafae : steel);
    if (step) box(cx - w / 2 + 0.025, b.yMax + 0.003, cz, 0.043, 0.006, d - 0.03, 0xe89c63);
  }
  // The open stair treads sit on two inclined steel stringers.
  const low = TRAMPOLINE_STEPS[0],
    high = TRAMPOLINE_STEPS.at(-1);
  for (const side of [-1, 1]) {
    const cz = side * 0.4,
      cuts = [
        [low.xMin - x, 0.02],
        [high.xMax - x, high.yMin - 0.022],
      ];
    const [a, b] = cuts.map(([cx, cy]) => [
      [cx, cy, cz - 0.025],
      [cx, cy, cz + 0.025],
      [cx, cy + 0.055, cz + 0.025],
      [cx, cy + 0.055, cz - 0.025],
    ]);
    for (let i = 0; i < 4; i++) quad(a[i], a[(i + 1) % 4], b[(i + 1) % 4], b[i], i === 2 ? steel : foot);
  }
  // A rectangular steel ribbon viewed from above: the spring ends hook over the rim.
  for (let side = 0; side < 4; side++)
    for (let k = 0; k < 10; k++) {
      const t = ((k + 0.5) / 10) * 2 * half - half;
      const point = (u, v) => {
        const a = t + u,
          b = half + v;
        return side === 0
          ? [a, height - 0.025, b]
          : side === 1
            ? [-b, height - 0.025, a]
            : side === 2
              ? [-a, height - 0.025, -b]
              : [b, height - 0.025, -a];
      };
      let old = 0;
      for (let j = 0; j < 7; j++) {
        const next = j === 6 ? 0 : j % 2 ? 0.03 : -0.03,
          from = 0.006 + j * 0.03,
          to = from + 0.03;
        quad(
          point(old - 0.012, from),
          point(old + 0.012, from),
          point(next + 0.012, to),
          point(next - 0.012, to),
          j % 2 ? 0x798b93 : 0xcbdde0
        );
        old = next;
      }
    }
});

// Subdivide on cloth-cell boundaries. Woven bands and the centre stitch follow the
// same bilinear height field as the feet, including an off-centre travelling wave.
const divisions = (size - 1) * 2,
  stride = (2 * half) / divisions;
const colours = [0x314854, 0x374c55],
  edge = 0x65818b,
  thread = 0xe7c3a0;
let prior = '',
  mesh;
export function trampolineMat(state) {
  const packed = state.heights ? state.snapshot() : state;
  const key = packed.filter((_, i) => !(i % 2)).join(',');
  if (mesh && key === prior) return mesh;
  const nodes = Array.from({ length: divisions + 1 }, (_, j) =>
    Array.from({ length: divisions + 1 }, (_, i) => {
      const dx = i * stride - half,
        dz = j * stride - half;
      return [dx, trampolineHeight(state, x + dx, z + dz), dz];
    })
  );
  mesh = model(({ quad }) => {
    for (let j = 0; j < divisions; j++)
      for (let i = 0; i < divisions; i++) {
        const a = nodes[j][i],
          b = nodes[j][i + 1],
          c = nodes[j + 1][i + 1],
          d = nodes[j + 1][i];
        const light = Math.max(
          0.61,
          Math.min(1.28, 1 + (0.65 * (b[1] - a[1]) - 0.44 * (d[1] - a[1])) / stride)
        );
        const border = i === 0 || j === 0 || i === divisions - 1 || j === divisions - 1;
        quad(a, b, c, d, tint(border ? edge : colours[(i + j) % 2], light));
      }
    // A narrow stitched cross is easy to follow when the central grid is deflected.
    for (const alongX of [true, false])
      for (let i = -2; i < 2; i++) {
        const point = (a, b) => {
          const sx = alongX ? a : b,
            sz = alongX ? b : a;
          return [sx, trampolineHeight(state, x + sx, z + sz) + 0.008, sz];
        };
        const a = i * stride + 0.019,
          b = (i + 1) * stride - 0.019,
          w = 0.029;
        quad(point(a, -w), point(b, -w), point(b, w), point(a, w), thread);
      }
  });
  prior = key;
  return mesh;
}
// Each ring samples the shared cloth in world coordinates. The rim is pinned;
// the narrow woven bands and centre stitch make the displacement legible.
let towerMesh, towerKey;
export function towerTrampolineMat(state = []) {
  const {half:radius, height:rimY} = TOWER_TRAMPOLINE;
  const packed = state.heights ? state.snapshot() : state;
  // 🏷️ (The key is the cloth's shape to the nearest 2 mm: a mat at rest is the same mesh frame after frame, so it is kept on the card (resident.mjs) instead of made again for a sub-millimetre stir.)
  const key = packed.filter((_,i) => !(i % 2)).map((h) => Math.round(h * 500)).join(',');
  if (towerMesh && key === towerKey) return towerMesh;
  const sectors = 48, rings = 9, nodes = [];
  for (let ring = 0; ring <= rings; ring++) {
    const band = [], r = ring * (radius-.12) / rings;
    for (let i=0; i<sectors; i++) {
      const a = 2*Math.PI*i/sectors, x = r*Math.sin(a), z = r*Math.cos(a);
      band.push([x, trampolineHeight(state,x,z,TOWER_TRAMPOLINE), z]);
    }
    nodes.push(band);
  }
  towerMesh = model(({tri,quad}) => {
    for (let i=0; i<sectors; i++) {
      const j = (i+1)%sectors;
      for (let n=1; n<=rings; n++) {
        const a=nodes[n-1][i], b=nodes[n][i], c=nodes[n][j], d=nodes[n-1][j];
        const shade = Math.max(.65, Math.min(1.3, 1 + .45*(b[1]-a[1])));
        const color = tint(n === 1 ? 0x7dbdb3 : (n+i)%2 ? 0x344953 : 0x40575e, shade);
        if (n === 1) tri(a,b,c,color);
        else quad(a,b,c,d,color);
      }
      const lip = (k,y) => [Math.sin(2*Math.PI*k/sectors)*radius,y,Math.cos(2*Math.PI*k/sectors)*radius];
      const a=lip(i,rimY), b=lip(j,rimY);
      quad(nodes[rings][i],a,b,nodes[rings][j], i%4 ? 0xd58759 : 0xffbd77);
      quad(a,lip(i,rimY-.18),lip(j,rimY-.18),b,0x8d5345);
    }
    for (const across of [false,true]) {
      const stitch=(l,w) => {
        const x=across?l:w, z=across?w:l;
        return [x,trampolineHeight(state,x,z,TOWER_TRAMPOLINE)+.018,z];
      };
      for(let k=-4;k<4;k++) {
        const a=k*.21+.018, b=(k+1)*.21-.018;
        quad(stitch(a,-.036),stitch(a,.036),stitch(b,.036),stitch(b,-.036),thread);
      }
    }
  });
  towerKey=key;
  return towerMesh;
}
// One sheet of muted teal rubber stays in the bowl through every wash.
// (`BOWL_MAT_SIDES`: the straight cuts of its round rim; the court's hole is cut to the same count, view.mjs.)
const sectors = 64, rings = 16, teal = 0x559b98;
export const BOWL_MAT_SIDES = sectors;
// The marble cutout is exactly the size of the outer pad. A flat inlay
// replaces the entire sprung bed, including its frame, for Raxball.
let kickoff;
export function kickoffCircle() {
  return kickoff ??= model(({tri,quad}) => {
    const edge = BOWL_TRAMPOLINE.half + BOWL_TRAMPOLINE.ring;
    const at = (i,r,y=0) => [r*Math.sin(i*2*Math.PI/sectors),y,r*Math.cos(i*2*Math.PI/sectors)];
    const ice = 0xc6fff4;
    for (let i=0; i<sectors; i++) {
      const ring = (a,b,ink) => quad(at(i,a),at(i,b),at(i+1,b),at(i+1,a),ink);
      tri([0,0,0],at(i,.17),at(i+1,.17),ice);
      ring(.17,2.28,0x146263);
      ring(2.28,2.36,ice);
      ring(2.36,edge-.15,0x155157);
      ring(edge-.15,edge-.09,ice);
      ring(edge-.09,edge,0x10333e);
    }
    for (const sign of [-1,1]) {
      const near=.17*sign, far=(edge-.15)*sign;
      quad([-.035,.003,near],[.035,.003,near],[.035,.003,far],[-.035,.003,far],ice);
    }
  });
}
// 📺 The videotramp (2026-12-19, @jeffrey: "can it be a live kidlisp $roz buffer … to center it on the tramp there … a 'videotramp' is what we can call it"): the cloth alone, wearing a running KidLisp piece as its picture (textures.mjs `$code`), the picture's middle on the mat's middle and its top to the north. It is a mesh of its own because it is a screen (view.mjs marks it: it gives its own light, where the frame round it takes the sun's), and the frame is then made without a cloth (`part`). `VIDEOTRAMP`: the piece and its pixels a side, fixed, so a bounce that takes the eye far off never starts the program again at another size.
export { VIDEOTRAMP } from './videotramp.mjs';
const SCREEN_INK = 0xdbdbdb; // (under white, so the lit side of a dent has somewhere to go)
function at(i,r,y=0) {
  const a = 2*Math.PI*i/sectors;
  return [r*Math.sin(a), y, r*Math.cos(a)];
}

// The quarter-pipe starts at the spring guard. An unrailed orange lip
// marks the jump, with a matching stripe at the waterline.
export function trampBowlHull(stone) {
  const {half,outer,lip} = TRAMP_BOWL;
  const bank = bowlRings(half).slice(1).map(r => [r,bowlHeight(r,0,half)]);
  const paint = [0xff6433,0x152838,0x46b5b7,0xff6032,0x193148,0x14263a,0x122034];
  return model(({quad,tri}) => {
    for (let i=0;i<sectors;i++) {
      const j=i+1, light=.83+.17*Math.cos((i+.5)*2*Math.PI/sectors-2.4);
      const band = (a,y,b,v,ink,stonework=false) => {
        const face=[at(i,a,y),at(i,b,v),at(j,b,v),at(j,a,y)];
        // Unwrap the bank along its rising radius to avoid stretching
        // the stone into streaks on the steepest part of the wall.
        const skin=stonework ? {texture:stone,uv:face.map(([x,h,z])=>{
          const scale=(1+h/Math.hypot(x,z))/3;
          return [x*scale,z*scale];
        })} : null;
        quad(...face,ink,skin);
      };
      const glaze = h => tint(0xb3f4eb, (.68+.32*h/lip)*light);
      for (let n=1;n<bank.length;n++) {
        const [a,y]=bank[n-1], [b,v]=bank[n];
        band(a,y,b,v,[glaze(y),glaze(v),glaze(v),glaze(y)],true);
      }
      band(half,lip,outer-.23,lip,i<2 || i>=sectors-2 ? 0xffcc69 : 0xe2f3ee,true);
      band(outer-.23,lip,outer,lip,0xff7036);
      for (let n=1;n<TRAMP_HULL.length;n++) {
        const [a,y]=TRAMP_HULL[n-1], [b,v]=TRAMP_HULL[n], ink=paint[n-1];
        if (b) band(a,y,b,v,tint(ink,light));
        else tri(at(i,a,y),[0,v,0],at(j,a,y),ink);
      }
    }
  });
}

function bowlBed(rubber, part, video, g, announcer) {
  const cloth = g.half - g.springs, pad = g.half + g.ring;
  // Raxball's rubber shader recognises UVs between -65 and -62. Keep
  // its studs in one continuous sheet across all the seams and bounces.
  // (The mat is wider than that window: each face is slid back into it by
  // whole repeats of the studs, RUBBER_REPEAT, which leaves no seam.)
  const uvs = (...face) => {
    const slide = (k) => Math.round(face.reduce((sum,p) => sum + p[k]*.8, 0)/face.length/RUBBER_REPEAT)*RUBBER_REPEAT;
    const sx = slide(0), sz = slide(2);
    return face.map(([x,,z]) => [-63.5 + x*.8 - sx, -63.5 + z*.8 - sz]);
  };
  const nodes = Array.from({length:rings+1}, (_,n) => Array.from({length:sectors}, (_,i) => at(i,n*cloth/rings)));
  const frames = (...face) => face.map(([x,,z]) => [.5 + x/(2*cloth), .5 - z/(2*cloth)]);
  const ink = video==null ? teal : SCREEN_INK, wear = video==null ? uvs : frames, texture = video ?? rubber;
  const surface = model(({tri,quad}) => {
    if (part !== 'frame') for (let n=1; n<=rings; n++) for (let i=0; i<sectors; i++) {
      const j=(i+1)%sectors, a=nodes[n-1][i], b=nodes[n][i], c=nodes[n][j], d=nodes[n-1][j];
      const skin=texture==null ? null : {texture,uv:n===1 ? wear(a,b,c) : wear(a,b,c,d)};
      if (n===1) tri(a,b,c,ink,skin);
      else quad(a,b,c,d,ink,skin);
    }
    if (part !== 'cloth') for (let i=0; i<sectors; i++) {
      const j=(i+1)%sectors;
      const rim = [at(i,g.half), at(j,g.half)], edge = [at(i,pad), at(j,pad)];
      quad(nodes[rings][i],rim[0],rim[1],nodes[rings][j], i%2 ? 0x0b0e11 : 0x59676d);
      // Recessed drain slots sit outside the springs. The rails stay
      // level with the approach so a skateboard rolls over the rim.
      const inner = g.half+.018, outer = pad-.022;
      quad(rim[0],edge[0],edge[1],rim[1],0x081620);
      for (const [r,s,ink] of [[g.half,inner,0x86a1a7],[outer,pad,0xb4c7bd]])
        quad(at(i,r,.003),at(i,s,.003),at(j,s,.003),at(j,r,.003),ink);
      for (const k of [i,i+.5])
        quad(at(k,inner,.004),at(k+.1,outer,.004),at(k+.23,outer,.004),at(k+.13,inner,.004),
          i%8 < 2 && announcer != null ? (announcer ? 0x80fcd1 : 0xe65b4c) : i%5 ? 0x7d959c : 0xffbb66);
    }
  });
  // Sample each cloth point once, including where the spring meets the
  // cloth. The other end of the spring and both drain rails stay fixed.
  const points=new Map();
  for (let i=0;i<surface.length;i+=6) {
    const x=surface[i],z=surface[i+2];
    if (Math.hypot(x,z)>cloth+.001) continue;
    const key=x+','+z;
    if (!points.has(key)) points.set(key,{x:x+g.x,z:z+g.z,vertices:[]});
    points.get(key).vertices.push(i);
  }
  return {g,rubber,part,video,announcer,surface,points:[...points.values()]};
}

// 🫧 Smooth shading (2026-12-19, @jeffrey: "can the tramp be smooth shaded now … so it looks really cool when u bounce"): every corner that meets at a point of the cloth takes the one light, worked out from the cloth's own slope there, so a dent is a rounded bowl of light and shadow with no face showing. `MAT_SUN`: where that light comes from (fixed: the cloth at rest is one flat colour under any sky); `MAT_CONTRAST`: how hard a slope turns it.
export const RUBBER_REPEAT = 1/15; // (the studs repeat every 1/30 across and 2/30 along: platform-material.mjs ballRubberShader)
const MAT_SUN = [-.49, .78, .39], MAT_CONTRAST = 2, REACH = .09;
export function bowlMatLight(state, x, z, g = BOWL_TRAMPOLINE) {
  const h = (dx,dz) => trampolineHeight(state,x+dx,z+dz,g);
  return litFrom(h(0,0), h(REACH,0), h(-REACH,0), h(0,REACH), h(0,-REACH));
}

// The light at a place on the cloth, from the heights at it and a reach to each side.
const litFrom = (y, east, west, south, north) => {
  const sx = (east-west)/(2*REACH), sz = (south-north)/(2*REACH);
  const facing = (MAT_SUN[1] - sx*MAT_SUN[0] - sz*MAT_SUN[2]) / Math.hypot(sx,1,sz) / MAT_SUN[1];
  return Math.max(.42, Math.min(1.7, (1 + .3*y) * (1 + MAT_CONTRAST*(facing-1)))); // (a little darker with depth, as it was all there was before; the slope does the rest)
};
// A bed's mesh as the cloth now lies, kept until the cloth moves 2 mm.
// (No channel goes over 1.45: above it the card reads a mark, not a colour.)
// Each point keeps where it and its four neighbours lie on the lattice
// (trampoline.mjs clothSample), so a moving cloth costs sums, not lookups.
const lattice = new Float64Array(49);
function sprung(slot, state) {
  const packed = state.heights ? state.snapshot() : state;
  let key = '';
  for (let i = 0; i < packed.length; i += 2) key += Math.round(packed[i] * 500) + ',';
  if (slot.mesh && key === slot.key) return slot.mesh;
  slot.key = key;
  const {surface,points,g}=slot.bed;
  if (!packed.length) return slot.mesh=surface;
  const mesh=surface.slice(), skin=skinOf(surface);
  if (skin) setSkin(mesh,skin);
  const heights = clothHeights(state, lattice);
  for (const point of points) {
    const {x,z,vertices} = point;
    const at = point.at ??= [[0,0],[REACH,0],[-REACH,0],[0,REACH],[0,-REACH]].map(([dx,dz]) => clothSample(g,x+dx,z+dz));
    const y=sampledHeight(heights,at[0]);
    const light=litFrom(y, sampledHeight(heights,at[1]), sampledHeight(heights,at[2]), sampledHeight(heights,at[3]), sampledHeight(heights,at[4]));
    for (const i of vertices) {
      mesh[i+1]=y;
      for (let k=i+3;k<i+6;k++) mesh[k]=Math.min(1.45,mesh[k]*light);
    }
  }
  return slot.mesh=mesh;
}
// Each bed keeps its own mesh while the other one moves.
const beds = new WeakMap();
function bedMeshes(g) {
  if (!beds.has(g)) beds.set(g, {mat:{}, tv:{}});
  return beds.get(g);
}
// (`bare`: the frame alone, the videotramp's cloth being drawn over its middle.)
export function bowlTrampolineMat(state = [], rubber, bare = false, announcer, g = BOWL_TRAMPOLINE) {
  const {mat} = bedMeshes(g);
  const part = bare ? 'frame' : 'whole';
  if (!mat.bed || rubber!==mat.bed.rubber || part!==mat.bed.part || announcer!==mat.bed.announcer) {
    mat.bed=bowlBed(rubber,part,null,g,announcer);
    mat.mesh=null;
  }
  return sprung(mat,state);
}
export function videotramp(state = [], video, g = BOWL_TRAMPOLINE) {
  const {tv} = bedMeshes(g);
  if (!tv.bed || video!==tv.bed.video) {
    tv.bed=bowlBed(null,'cloth',video,g);
    tv.mesh=null;
  }
  return sprung(tv,state);
}

// Print on the actual sprung vertices, so both screens sink with a foot.
// The animals stand upright when approached from the main bowl.
const inkLayers = new WeakMap();
export function trampInkLayer(cloth,key) {
  const skin = skinOf(cloth);
  let ink = inkLayers.get(skin);
  if (!ink || ink.skin[0]!==key) {
    const print = skin.slice();
    for (let i=0;i<print.length;i+=SKIN_FLOATS) {
      print[i]=key;
      for (let v=2;v<SKIN_FLOATS;v+=2) print[i+v]=1-skin[i+v];
    }
    ink={skin:print};
    inkLayers.set(skin,ink);
  }
  if (ink.cloth!==cloth) {
    ink.cloth=cloth;
    ink.layer=cloth.subarray();
    setSkin(ink.layer,ink.skin);
  }
  return ink.layer;
}

// Gather the picture into concentric folds at the springs. The inner
// edge carries the centre of the video all the way out to the rim.
export function retractingMat(hole, video) {
  const rim=BOWL_TRAMPOLINE.half-BOWL_TRAMPOLINE.springs;
  const fold=Math.min(.08,hole*.2,(rim-hole)*.2);
  const ink=video==null ? teal : SCREEN_INK;
  return model(({quad})=>{
    const row=(j,i)=>{
      const u=j/6, r=hole+(rim-hole)*u, a=i*2*Math.PI/sectors;
      const x=Math.sin(a), z=Math.cos(a);
      return {p:[x*r,j%2 ? -fold : 0,z*r], uv:[.5+x*u*.5,.5-z*u*.5]};
    };
    for (let i=0;i<sectors;i++) {
      let a=row(0,i), b=row(0,i+1);
      for (let j=1;j<=6;j++) {
        const c=row(j,i), d=row(j,i+1);
        quad(a.p,c.p,d.p,b.p,j%2 ? tint(ink,1-.34*fold/.08) : ink,
          video==null ? null : {texture:video,uv:[a.uv,c.uv,d.uv,b.uv]});
        a=c; b=d;
      }
    }
  });
}
export function drawTrampoline(draw, state) {
  draw(chassis, x, 0, z);
  draw(trampolineMat(state), x, 0, z, 0, 0, 1, 0, false);
}

// The bead uses fractional room time. Its bed follows the local player's cloth contact.
export function bounceCue(p, input, matPhase, geometry = TRAMPOLINE) {
  const beat = p?.trampolineBeat;
  const near =
    p?.alive &&
    !p.bike &&
    !p.balloon &&
    (geometry.round ? Math.hypot(p.x-geometry.x, p.z-geometry.z) : Math.max(Math.abs(p.x-geometry.x),Math.abs(p.z-geometry.z))) < geometry.half + .35 &&
    p.y >= geometry.height + 1 && p.y < geometry.height + 2.5;
  if (!p?.alive || p.bike || p.balloon || (!beat && !near)) {
    return null;
  }
  const result = beat?.result;
  const label = input === 'pad' ? 'A' : input === 'touch' ? 'jump' : 'Space';
  const contact = p.trampoline?.origin != null;
  const ticks = contact ? (matPhase ?? p.trampoline.ticks) : 0;
  const title = 'hold ' + label;
  const state = contact ? '' : result === 'good' ? 'full' : result === 'miss' ? '' : result || '';
  return {title, state, contact, ticks, load:beat?.load || 0};
}
export function bounceChart(cue, at, W, H, U) {
  const {release} = TRAMPOLINE_TIMING;
  const charcoal = 0x18252d, green = 0x74dfac, gold = 0xffc66a, white = 0xf3f1df;
  const bar = at.w - 4 * U, ink = cue.state === 'full' ? green : gold;
  return model(({ rect, small }) => {
    const pixel = (x, y, w, h, color, depth = 0.000002) =>
      rect(W / 2 - at.x - x - w, H / 2 - at.y - y - h, depth, w, h, color);
    const text = (s, x, y, color) => small(s, at.x + x - W / 2, H / 2 - at.y - y, 0.000001, U, color);
    pixel(0, 0, at.w, at.h, charcoal, 0.000004);
    text(cue.title, 2 * U + (smallWidth(cue.title) * U) / 2, 3 * U, white);
    text(cue.state, at.w - 2 * U - (smallWidth(cue.state) * U) / 2, 3 * U, ink);
    const gx = 2 * U,
      gy = 14 * U;
    pixel(gx, gy, bar, 3 * U, 0x556673, 0.000003);
    const atTick = tick => gx + Math.round((bar - U) * Math.min(1, tick / release));
    if (cue.contact && cue.load) pixel(gx, gy, bar * cue.load, 3 * U, green);
    if (cue.contact) pixel(atTick(cue.ticks), gy - 3 * U, U, 9 * U, white, .000001);
  });
}
