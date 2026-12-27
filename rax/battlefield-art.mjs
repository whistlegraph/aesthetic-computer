// The two yards use the physics solids for every floor, riser and wall.
// The distant model omits the small fittings drawn on the faces.
import { model, tint } from './paint.mjs';
import { keyOf } from './texture-keys.mjs';
import { FOUNDRY } from './partitions.mjs';
import { FOUNDRY_MAT, WING_DEPTH } from './battlefields.mjs';
import { HALLS, hallFar, turn } from './zombie-loop.mjs';
import { trampolineHeight } from './trampoline.mjs';

const TAU = Math.PI*2;
const iron = 0x24354a, blue = 0x266073, rim = 0x0f2534, ice = 0x78fff3;
const yellow = 0xffc54e, heat = 0xff631f, ember = 0xb73322;
const azure = 0x116881, lapis = 0x16415b, chalk = 0xffebb6, rust = 0xb84726;
const steel = {
  floor:0x65889a, wall:0x4a607a, deck:0x8dacbe, step:0x87a5b1, pier:0x476677,
  kiln:0xbd5131, crate:0xde8c38, baffle:0x437082,
};
const stone = {
  wall:0xf0b476, floor:0xc68a55, bank:0xffdc92, bridge:0xffd889, pier:0xb96842,
  step:0xecaf6f, screen:0xd57a4e, parapet:0xf3af69, gate:0xffcf81, tower:0xef9651, stall:0xffc575,
};

// The halls of the loop, each in two or three colours of its own.
const halls = [
  {floor:0x3b2226, wall:0x7d2320, ceiling:0x54191b, kiln:0x9c2f1f},
  {floor:0xe9cf95, wall:0xf6b733, containers:[0xf0437c,0x12a79d,0x3a6be0,0xfff3dc]},
  {floor:0x2c7a52, wall:0xdcefdc, bank:[0x3fae6b,0x57c97f], pier:0xf7fff4},
  {floor:0xf6f0f7, wall:0xf06aa8, press:0x6a1f63},
];
const colourOf = ({hall,field,tone}, metal) => {
  const of = halls[hall];
  if (!of) return (metal ? steel : stone)[field];
  return field==='container' ? of.containers[tone] : field==='bank' ? of.bank[tone] : of[field];
};

// A tile of rolled steel or sun-baked stone. Keep the variations in the
// texture so a long uninterrupted wall is still a single quad.
function material(metal) {
  const paint = (pixels,w,h) => {
    let seed = 729;
    const noise = () => (seed = Math.imul(seed,1664525)+1013904223 >>> 0)/4294967296;
    for (let y=0; y<h; y++) {
      const row = Math.floor(y*4/h), grain = noise();
      for (let x=0; x<w; x++) {
        const u = (x*2/w + (metal ? 0 : .5*(row%2)))%1, v = y*(metal?2:4)/h%1;
        const d = Math.min(u,1-u,v,1-v);
        let tone = metal ? 219 + 13*grain + 22*noise() : 238 + 14*noise() - 10*Math.sin((u*3+v)*6.28);
        if (metal) {
          if (d<.02) tone *= .58;
          else if (Math.hypot(Math.min(u,1-u)-.075,Math.min(v,1-v)-.075)<.027) tone*=.45;
        } else if (d<.012+noise()*.012) tone*=.82;
        const i = (y*w+x)*4;
        pixels[i] = pixels[i+1] = pixels[i+2] = Math.min(255,tone);
        pixels[i+3] = 255;
      }
    }
  };
  paint.still = true;
  return paint;
}
export const steelTexture = material(true), sandstoneTexture = material(false);

function surface({quad,hull}, b, metal, texture) {
  const {xMin:x, xMax:X, zMin:z, zMax:Z, yMin:y, yMax:Y, field:name} = b;
  const c = colourOf(b,metal), wall = name==='wall';
  const side = tint(c,metal ? .78 : .83), low = tint(side,b.hall==null ? .66 : .86);
  const wear = (u,v,U,V) => ({texture,uv:[[u,v],[U,v],[U,V],[u,V]]});
  const w=metal?3:3.6, h=metal?3:2.2;
  const front = [low, low, c,c], ends = [low,low,side,side];
  quad([x,y,z],[X,y,z],[X,Y,z],[x,Y,z],front,wear(x/w,y/h,X/w,Y/h));
  quad([X,y,Z],[x,y,Z],[x,Y,Z],[X,Y,Z],front,wear(X/w,y/h,x/w,Y/h));
  quad([x,y,Z],[x,y,z],[x,Y,z],[x,Y,Z],ends,wear(Z/w,y/h,z/w,Y/h));
  quad([X,y,z],[X,y,Z],[X,Y,Z],[X,Y,z],ends,wear(z/w,y/h,Z/w,Y/h));
  const floor = (a,b,d,e) => quad([a,Y,d],[b,Y,d],[b,Y,e],[a,Y,e],c,wear(a/w,d/w,b/w,e/w));
  if (metal && x<0 && X>0 && z<0 && Z>0) {
    const r = FOUNDRY_MAT.half;
    floor(x,X,z,-r); floor(x,X,r,Z); floor(x,-r,-r,r); floor(r,X,-r,r);
    // The square aperture meets the round spring on all four sides.
    const edge = (i,outer) => {
      const a=i*TAU/40, u=Math.cos(a), v=Math.sin(a), s=outer ? r/Math.max(Math.abs(u),Math.abs(v)) : r;
      return [s*u,0,s*v];
    };
    for (let i=0;i<40;i++) quad(edge(i,false),edge(i,true),edge(i+1,true),edge(i+1,false),iron);
  } else floor(x,X,z,Z);
  quad([x,y,Z],[X,y,Z],[X,y,z],[x,y,z],name==='ceiling' ? c : metal ? rim : 0x884935);
  if (!b.slab) hull((x+X)/2,(y+Y)/2,(z+Z)/2,X-x,Y-y,Z-z);
  if (wall || name==='step') return;
  if (metal && name==='deck') {
    // Exposed lips carry a striped toe board. Joints inside the gallery
    // have no rail: every side can be used as a takeoff.
    for (const a of [z-.012,Z+.012])
      quad([x,Y-.18,a],[X,Y-.18,a],[X,Y-.055,a],[x,Y-.055,a],yellow);
    for (const a of [x-.012,X+.012])
      quad([a,Y-.18,z],[a,Y-.18,Z],[a,Y-.055,Z],[a,Y-.055,z],yellow);
  }
}

function band({quad}, b, lo, hi, ink) {
  const x=b.xMin-.012, X=b.xMax+.012, z=b.zMin-.012, Z=b.zMax+.012;
  for (const a of [z,Z]) quad([x,lo,a],[X,lo,a],[X,hi,a],[x,hi,a],ink);
  for (const a of [x,X]) quad([a,lo,z],[a,lo,Z],[a,hi,Z],[a,hi,z],ink);
}

// A flared furnace port in the end wall, with a hot throat and bolted lip.
function mouth({quad,tri}, x, y, z, r, side) {
  const point = (i,k,d) => [x + r*k*Math.cos(i*TAU/32),y + r*k*Math.sin(i*TAU/32),z-side*d];
  for (let i=0; i<32; i++) {
    const ring = (r0,d0,r1,d1,c) => quad(point(i,r0,d0),point(i+1,r0,d0),point(i+1,r1,d1),point(i,r1,d1),c);
    ring(1.08,.02,1,.17,i%2 ? blue : iron);
    ring(1,.17,.84,.18,i%4 ? rim : 0x92bcc2);
    ring(.84,.18,.73,.14,0x671f22);
    ring(.73,.14,.6,.07,heat);
    ring(.6,.07,.5,.045,i%2 ? yellow : 0xff9739);
    tri(point(i,.5,.045),point(i+1,.5,.045),[x,y,z-side*.025], [yellow,yellow,0xfffaca]);
  }
}

// What stands in a hall is drawn plainly: one mark on each thing.
function hallArt(mesh, b) {
  const {quad} = mesh, {xMin:x,xMax:X,zMin:z,zMax:Z,yMin:y,yMax:Y} = b;
  // The same panel on all four sides, `d` in from the corners.
  const sides = (d,out,lo,hi,ink) => {
    for (const a of [z-out,Z+out]) quad([x+d,lo,a],[X-d,lo,a],[X-d,hi,a],[x+d,hi,a],ink);
    for (const a of [x-out,X+out]) quad([a,lo,z+d],[a,lo,Z-d],[a,hi,Z-d],[a,hi,z+d],ink);
  };
  if (b.field==='kiln') {
    sides(.3,.03,.45,3.8,0x2a0d10);
    sides(.5,.08,.65,3.6,[yellow,yellow,heat,heat]);
  } else if (b.field==='container') {
    const c = colourOf(b,true);
    for (let k=0;k<3;k++) band(mesh,b,y+.5+k*.8,y+.62+k*.8,tint(c,.72));
  } else if (b.field==='press') {
    for (const v of [1.1,4.6,8.1]) band(mesh,b,v,v+.35,0xff8fc4);
  } else if (b.field==='pier') band(mesh,b,8.2,8.9,0x2c7a52);
}

function foundryArt(mesh, field) {
  const {box,quad} = mesh;
  for (const b of field.boxes) {
    if (b.hall!=null) { hallArt(mesh,b); continue; }
    const {xMin:x,xMax:X,zMin:z,zMax:Z,yMin:y,yMax:Y} = b, mid=(x+X)/2;
    if (b.field==='kiln') {
      band(mesh,b,0,.27,rim);
      band(mesh,b,3,3.35,iron);
      band(mesh,b,5.2,5.48,rim);
      band(mesh,b,5.63,5.78,yellow);
      for (const side of [-1,1]) {
        const face=(side===1?Z:z)+side*.025;
        for (let k=0;k<3;k++) {
          const yy = 3.78 + k*.47;
          quad([x+.18,yy,face],[X-.18,yy,face],[X-.18,yy+.32,face],[x+.18,yy+.32,face],[heat,heat,0xffdd59,0xffdd59]);
        }
        // The air intakes throw a little light under the catwalks.
        const grille = face+side*.035;
        quad([x+.27,.52,face],[X-.27,.52,face],[X-.27,1.59,face],[x+.27,1.59,face],rim);
        for (let k=0;k<7;k++) {
          const u = x+.4+k*.24;
          quad([u,.65,grille],[u+.15,.65,grille],[u+.15,1.45,grille],[u,1.45,grille],
            [heat,heat,yellow,yellow]);
        }
        for (const a of [x+.12,X-.12]) box(a,2.88,face,.13,5.76,.13,rim,blue);
      }
    } else if (b.field==='step') {
      const [a,A,front,back] = b.lip ?? (mid<0 ? [x,X,z,z+.09] : [x,X,Z,Z-.09]);
      quad([a,Y+.007,front],[A,Y+.007,front],[A,Y+.007,back],[a,Y+.007,back],yellow);
    } else if (['crate','baffle','pier'].includes(b.field)) {
      band(mesh,b,y+.05,y+.2,rim);
      band(mesh,b,Y-.23,Y-.07,rim);
      for (const a of [z-.025,Z+.025]) {
        for (const t of [x+.16,X-.16]) box(t,(Y+y)*.5,a,.14,Y-y,.06,iron,rim);
        const col = b.field==='crate' ? yellow : ice;
        for (let i=-1;i<=1;i++) {
          const w = mid+i*.32, v=(Y+y)*.5;
          quad([w-.18,v-.22,a],[w+.02,v-.22,a],[w+.18,v+.22,a],[w-.02,v+.22,a],col);
        }
      }
    }
  }
  if (field.yard===false) return;
  // Slip-resistant edge paint and floodlights guide the two climbs.
  for (const s of [-1,1]) {
    mouth(mesh,0,3.34,s*15.5,2.55,s);
    for (let j=-3;j<=3;j++) {
      const x = j*4.35;
      if (j) box(x,4.7,s*15.39,.29,9.4,.22,iron,rim,blue);
      box(s*15.39,4.7,x,.22,9.4,.31,iron,rim,blue);
      for (let n=0;n<2;n++) {
        const y=7.7+n*.68, c=(j+n)%3 ? 0x829eaf : 0xb4f6ff;
        box(x,y,s*15.46,3.86,.54,.06,c,blue);
        box(s*15.46,y,x,.06,.54,3.86,blue,c);
      }
      if (j) box(x,5.5,s*15.23,1.85,.12,.1,ice,blue);
      box(s*15.23,5.5,x,.1,.12,1.85,blue,ice);
    }
    for (const v of field.gates ? [6.89,9.19] : [2.5,6.89,9.19]) {
      box(0,v,s*15.28,31,.19,.18,rim,iron,blue);
      box(s*15.28,v,0,.18,.19,30.5,rim,iron,blue);
    }
    if (!field.gates) for (const v of [1.2,1.56]) {
      box(s*15.24,v,0,.22,.23,30.6,iron,v===1.2?ember:heat,yellow);
      for (const t of [-9.3,9.3]) box(t,v,s*15.24,12,.23,.22,ember,rim,heat);
    }
    // A sawtooth roof open above the spring. The two halves leave an
    // uninterrupted flight path to the upper landings.
    for (let k=-2;k<=2;k++) {
      const z = k*6;
      box(s*12.3,9.66,z,7,.24,.22,blue,rim);
      box(s*12.3,10.85,z,7,.17,.18,blue,rim);
      for (let j=0;j<6;j++) {
        const x = s*(8.8+j*7/6), u=x+s*7/6;
        const y=j%2?10.86:9.66, v=j%2?9.66:10.86;
        quad([x,y-.08,z],[u,v-.08,z],[u,v+.08,z],[x,y+.08,z],iron);
      }
    }
    box(s*8.9,9.6,0,.23,.42,31,iron,rim,blue);
    for (let k=-3;k<=3;k++) box(s*8.9,9.35,k*4,.22,.06,2.2,ice,ice);
    // Corner stacks, ringed in signal red.
    for (const z of [-14.9,14.9]) {
      const x = s*14.9, base=9.4, h = s*z>0 ? 7.8 : 4.8;
      box(x,base+h/2,z,1.45,h,1.45,iron,rim);
      for (let n=0;n<3;n++) box(x,base+h-.45-n*1.25,z,1.52,.46,1.52,n===0?heat:ember,ember);
    }
    box(0,3.22,s*6.85,13.6,.065,.08,ice,blue);
    box(s*8.35,3.22,0,.08,.065,13.6,ice,blue);
    for (const z of [-9.8,-6.98,6.98,9.8]) box(s*5.2,3.607,z,9.6,.014,.075,yellow);
    for (const x of [-9.8,-6.98,6.98,9.8]) box(x,3.607,s*3.4,.075,.014,6.8,yellow);
  }
}

// The hot openings and the high blue utility lights stay visible in shadow.
// Match each strip to the actual face rather than lighting through the kiln.
export function foundryLight(field, volumes) {
  const hot = [1,.31,.045], cool = [.16,.8,1];
  for (const b of field.boxes) if (b.field === 'kiln' && b.hall!=null) {
    for (const z of [b.zMin-.1,b.zMax+.1]) volumes.line([b.xMin+.6,2,z],[b.xMax-.6,2,z],1.6,hot,.6);
    for (const x of [b.xMin-.1,b.xMax+.1]) volumes.line([x,2,b.zMin+.6],[x,2,b.zMax-.6],1.6,hot,.6);
  } else if (b.field === 'kiln') {
    for (const z of [b.zMin-.09,b.zMax+.09]) {
      volumes.line([b.xMin+.4,1.04,z],[b.xMax-.4,1.04,z],.95,hot,.62);
      for (let k=0;k<3;k++) {
        const y = 3.94+k*.47;
        volumes.line([b.xMin+.18,y,z],[b.xMax-.18,y,z],.52,hot,.76);
      }
    }
  }
  if (field.yard===false) return;
  for (const s of [-1,1]) {
    volumes.glint([0,3.34,s*15.21],3.6,hot,1.24);
    volumes.line([s*8.9,9.26,-13],[s*8.9,9.26,13],.59,cool,.4);
    for (const z of [-5.4,5.4])
      volumes.beam([s*8.9,9.2,z],[s*8.9,3.6,z],.35,2.1,cool,.145,30+s+z);
    if (!field.gates) volumes.line([s*15.06,1.62,-14],[s*15.06,1.62,14],.5,hot,.45);
    volumes.line([s*8.35,3.19,-6.8],[s*8.35,3.19,6.8],.7,cool,.34);
    volumes.line([-6.8,3.22,s*6.85],[6.8,3.22,s*6.85],.37,cool,.45);
  }
  volumes.glint([0,.05,0],1.45,cool,.46);
}

// The lintel meets the stepped inner curve of the opening. The keystone
// and jambs carry the same blue as the tiles along the two escape stairs.
function arch({quad}, {x,z,r,foot}) {
  for (const side of [-1,1]) {
    const face = z+side*.62;
    const at = (i,radius) => [x+Math.cos(i*Math.PI/18)*radius,foot+Math.sin(i*Math.PI/18)*radius,face];
    for (let i=0;i<18;i++) {
      const ink = i===8 || i===9 ? rust : i%2 ? azure : lapis;
      quad(at(i,r),at(i+1,r),at(i+1,r+.34),at(i,r+.34),ink);
      quad(at(i,r+.34),at(i+1,r+.34),at(i+1,r+.43),at(i,r+.43),chalk);
    }
    for (const s of [-1,1]) {
      const a = x+s*r, b=a+s*.34;
      quad([a,3,face],[b,3,face],[b,foot,face],[a,foot,face],azure);
    }
  }
}

function siltArt(mesh, field) {
  const {box,quad,tri} = mesh;
  for (const a of field.arches) arch(mesh,a);
  for (const b of field.boxes) {
    const {field:kind,xMin:x,xMax:X,zMin:z,zMax:Z,yMax:Y}=b, cx=(x+X)/2, cz=(z+Z)/2;
    if (kind==='tower' || kind==='stall') {
      const tower = kind==='tower', cloth = cx>0 ? azure : rust;
      band(mesh,b,3,3.42,tower?rust:azure);
      band(mesh,b,Y-.4,Y-.2,chalk);
      band(mesh,b,Y-.16,Y-.05,lapis);
      box(cx,Y+.085,cz,X-x+.26,.17,Z-z+.26,chalk,0xc77b4b);
      for (const s of [-1,1]) {
        const face = (s>0?Z:z)+s*.032;
        const end = (s>0?X:x)+s*.032;
        const slots = Math.floor((X-x)/.85);
        for (let i=0;i<slots;i++) {
          const a=x+(i+.5)*(X-x)/slots;
          if (tower) {
            box(a,Y-1.72,face,.46,1.92,.04,lapis);
            box(a,Y-1.72,face+s*.03,.16,1.92,.02,azure);
          } else box(a,Y-.46,face,.14,.15,.61,0x784236);
        }
        if (tower) {
          for (let j=0;j<6;j++) {
            const a=z+(j+.5)*(Z-z)/6;
            box(end,Y-1.72,a,.04,1.92,.61,lapis,lapis);
            box(end+s*.03,Y-1.72,a,.02,1.92,.2,azure,azure);
          }
          // Weathered ochre and enamel sunbursts make the two towers
          // easy to tell apart from the crossing.
          const disc = (i,r) => [end+s*.045,5.7+Math.sin(i*TAU/24)*r,cz+Math.cos(i*TAU/24)*r];
          for (let i=0;i<24;i++) {
            tri(disc(i,.82),disc(i+1,.82),disc(i,0),chalk);
            quad(disc(i,.85),disc(i+1,.85),disc(i+1,1.03),disc(i,1.03),cloth);
            if (!(i%2)) tri(disc(i,1.03),disc(i+2,1.03),disc(i+1,1.48),cloth);
          }
        } else {
          const width = (X-x)/9, eave=face+s*1.45;
          for (let i=0;i<9;i++) {
            const a=x+i*width, c=i%2?chalk:cloth;
            quad([a,Y-.52,face],[a+width,Y-.52,face],[a+width,Y-.9,eave],[a,Y-.9,eave],c);
            tri([a,Y-.9,eave],[a+width,Y-.9,eave],[a+width/2,Y-1.16,eave],c);
          }
          // A woven rug hangs from the closed end of each stall.
          const hang = (u,v) => [end,v,cz+u];
          const diamond = (r,c) => {
            const at = (u,v) => [end+s*(.045-.03*r),4.6+v,cz+u];
            quad(at(0,r),at(r,0),at(0,-r),at(-r,0),c);
          };
          quad(hang(-.88,3.63),hang(.88,3.63),hang(.88,5.68),hang(-.88,5.68),cloth);
          diamond(.73,chalk); diamond(.58,lapis); diamond(.41,chalk); diamond(.26,cloth);
          for (let i=-4;i<=4;i++) {
            const t=i*.19;
            tri(hang(t-.09,3.63),hang(t+.09,3.63),hang(t,3.46),i%2 ? chalk : cloth);
          }
          // Recessed timber shutters.
          for (let j=0;j<4;j++) {
            const a=cx+(j-1.5)*.49;
            box(a,4.04,face,.46,1.95,.035,j%2?0x663333:0x884435);
          }
        }
      }
    } else if (kind==='screen' || kind==='parapet') {
      band(mesh,b,3,3.21,rust);
      band(mesh,b,Y-.34,Y-.23,azure);
      band(mesh,b,Y-.21,Y-.12,lapis);
      if (kind==='screen') {
        for (const side of [-1,1]) for (let k=-1;k<=1;k++) {
          const v = (side>0?Z:z)+side*.02, a=cx+k*(X-x)*.28, yy=4.32;
          quad([a-.22,yy,v],[a,yy-.39,v],[a+.22,yy,v],[a,yy+.39,v],chalk);
        }
      }
    } else if (kind==='step') {
      const a = cx<0?Z:z;
      quad([x,Y+.008,a],[X,Y+.008,a],[X,Y+.008,a+Math.sign(cx)*.13],[x,Y+.008,a+Math.sign(cx)*.13],azure);
    } else if (kind==='bridge') {
      band(mesh,b,2.6,2.8,azure);
      for (const side of [-1,1]) {
        const a = side*2.72;
        box(cx,2.49,a,X-x,.12,.21,lapis);
        for (let i=1;i<5;i++) box(x+i*(X-x)/5,2.397,a,.8,.066,.16,0xffdf7b);
      }
    }
  }
  for (const s of [-1,1]) {
    // Traces left by a receding stream along the bed of the canal.
    for (let i=0;i<4;i++) {
      const x0=4.3*s*i, x1=x0+4.3*s;
      for (const z of [-.55,.55]) {
        const p = (a,v) => [x0+(x1-x0)*a,.012,z+v];
        quad(p(0,0),p(.5,.08),p(.5,.16),p(0,.08),azure);
        quad(p(.5,.08),p(1,0),p(1,.08),p(.5,.16),azure);
      }
    }
    for (let n=-5;n<=5;n++) {
      const a=n*3.2, high=n%3===0?2.4:1;
      box(a,8+high/2,s*17.72,1.7,high,.48,0xe89056,0xd18051,chalk);
      box(s*17.72,8+high/2,a,.48,high,1.7,0xe89056,0xd18051,chalk);
      if (!field.gates) for (const k of [-1,0,1]) {
        box(a+k*.72,6.5,s*17.47,.4,1.32,.045,lapis);
        box(s*17.47,6.5,a+k*.72,.045,1.32,.4,lapis,lapis);
      }
    }
    for (const h of field.gates ? [7.75] : [5.55,7.75]) {
      box(0,h,s*17.45,34.8,.15,.09,azure,azure);
      box(s*17.45,h,0,.09,.15,34.8,azure,azure);
    }
    // Two strands sag between the tall sides of the square.
    const knot = t => [(t-.5)*35,9.45-2.15*Math.sin(t*Math.PI),s*(5.8+3*t)];
    for (let i=0;i<32;i++) {
      const a=knot(i/32), b=knot((i+1)/32);
      quad(a,b,[b[0],b[1]+.04,b[2]],[a[0],a[1]+.04,a[2]],lapis);
      if (!(i%2)) {
        const tip=knot((i+.45)/32);
        tip[1]-=i%4 ? .95 : .72; tip[2]+=.26;
        tri(a,knot((i+.85)/32),tip,[azure,rust,chalk,0xeb9325][i/2%4]);
      }
    }
  }
}

// A landmark opposite each entrance is visible from the main yard.
function backWall(mesh,side,metal) {
  const {box,rect,quad,tri}=mesh, z=WING_DEPTH;
  if (metal) {
    for (const s of [-1,1]) {
      box(s*2.7,4.7,z-.07,.26,9.4,.14,iron,rim);
      box(s*2.7,2.65,z-.15,.13,3.9,.04,side==='west'?heat:ice);
    }
    box(0,5.5,z-.12,5.4,.22,.24,iron,rim);
    if (side==='north') return mouth(mesh,0,2.73,z,2.24,1);
    if (side==='east' || side==='west') {
      const hot=side==='west';
      rect(-2.4,.4,z-.02,4.8,4.4,rim);
      for (let i=0;i<8;i++) {
        const y=.56+i*.52;
        quad([-2.2,y,z-.04],[2.2,y,z-.04],[2.2,y+.32,z-.04],[-2.2,y+.32,z-.04],
          hot ? [ember,ember,heat,heat] : [iron,iron,blue,blue]);
      }
      for (const s of [-1,1]) box(s*1.5,2.6,z-.09,.15,4.4,.14,hot?iron:yellow);
      return;
    }
  } else {
    const dye=side==='north'?rust:side==='east'?azure:lapis;
    rect(-2.18,.35,z-.02,4.36,4.27,dye);
    for (const y of [.53,4.31]) rect(-2.18,y,z-.04,4.36,.12,chalk);
    if (side==='north' || side==='west') {
      for (const [r,c] of [[1.75,chalk],[1.5,lapis],[1.1,azure],[.76,chalk],[.5,rust]]) {
        const d=z-.09+r*.02;
        quad([0,2.5+r,d],[r,2.5,d],[0,2.5-r,d],[-r,2.5,d],c);
      }
      return;
    }
  }
  // A flywheel at the mill, radial tilework on the two sun walls.
  const at=(i,r)=>[r*Math.cos(i*TAU/24),2.5+r*Math.sin(i*TAU/24),z-.06];
  for (let i=0;i<24;i++) {
    quad(at(i,.55),at(i,1.31),at(i+1,1.31),at(i+1,.55),i%2 ? (metal?blue:rust) : (metal?ice:chalk));
    if (!(i%2)) tri(at(i,1.37),at(i+1,1.76),at(i+2,1.37),metal?yellow:chalk);
  }
}

// The number on a shutter is the wave that opens it. The two doors of a
// room share a sign and mesh, including the arrows across the open sill.
const signs = new Map();
function gateModel({wave,name,side,loop,home,shut,closed},open,metal) {
  const key = name+open+!!loop+!!shut+!!closed;
  if (!signs.has(key)) signs.set(key,model(mesh=>{
    const {box,rect,quad,text}=mesh;
    const ink = open ? 0x7bffbd : yellow, frame = metal ? iron : lapis;
    box(0,4,-.075,4.46,1,.15,frame,rim);
    rect(-2.18,3.58,-.16,4.36,.84,rim);
    text(name.toUpperCase(),0,4.25,-.17,.086,ink,true);
    for (const s of [-1,1]) {
      box(s*2.11,1.75,-.12,.22,3.5,.24,frame,rim);
      rect(s*2.11-.055,.08,-.25,.11,3.42,ink);
    }
    if (open) {
      if (!loop) backWall(mesh,side,metal);
      rect(-2,3.5,-.16,4,.07,ink);
      for (const z of [-1.4,-.55,.3]) for (const s of [-1,1]) {
        const x=s*.85;
        quad([x,.02,z],[0,.02,z+.38],[0,.02,z+.62],[x,.02,z+.24],ink);
      }
    } else {
      rect(-2,0,-.015,4,3.5,frame);
      for (let j=0;j<10;j++) rect(-2,.08+j*.35,-.025,4,.26,metal ? blue : rust);
      rect(-1.13,.4,-.04,2.26,2.7,rim);
      if (shut || closed || home) text(home ? 'HOME' : 'SHUT',0,2.1,-.05,.073,home ? ink : heat,true);
      else {
        text('WAVE',0,2.85,-.05,.073,ink,true);
        text(wave,0,2.08,-.05,.23,chalk);
      }
      for (const x of [-1.64,1.64]) for (let j=0;j<4;j++) {
        const y=.57+.67*j;
        quad([x-.18,y,-.04],[x+.18,y+.27,-.04],[x+.18,y+.53,-.04],[x-.18,y+.26,-.04],ink);
      }
    }
  }));
  return signs.get(key);
}

// Each hall has its name on the far wall over a line of its own colour.
const glow = [heat,0xfff3dc,0x8dffb8,0xff9fd0], fittings = [];
const places = [[6,2.9],[8,7.6],[7,7.8],[8,7.6]];
function hallModel(k) {
  return fittings[k] ??= model(({box,rect,text})=>{
    const ink=glow[k], b=hallFar(k), [a,y]=places[k];
    rect(-15.3,k ? 6.15 : 4.35,b-.06,44.6,.18,ink);
    rect(a-4.6,y,b-.1,9.2,1.3,rim);
    text(HALLS[k].toUpperCase(),-a,y+1.02,b-.12,.13,ink,true); // (set flipped, so along is negative)
  });
}
// The way out for a team that has come all the way round.
let wayOut;
const outModel = () => wayOut ??= model(({quad})=>{
  for (const z of [-9.6,-10.8,-12,-13.2]) for (const s of [-1,1])
    quad([s*.6,.02,z],[0,.02,z-.42],[0,.02,z-.7],[s*.6,.02,z-.28],0x7bffbd);
});

export function drawZombieGates(draw,field,volumes) {
  const metal=field.key===FOUNDRY.key;
  for (const k of field.halls || []) {
    draw(hallModel(k),0,0,0,k*Math.PI/2);
    if (volumes && k===0) {
      const p=turn(k,-14.5,hallFar(k)-.15), q=turn(k,28.5,hallFar(k)-.15);
      volumes.line([p.x,4.4,p.z],[q.x,4.4,q.z],.5,[1,.31,.045],.4);
    }
  }
  if (field.won) draw(outModel(),0,0,0,0);
  for (const g of field.gates) {
    const {x,z,floor,dx,dz,open}=g;
    draw(gateModel(g,open,metal),x,floor,z,Math.atan2(dx,dz));
    if (!volumes) continue;
    const lamp = (u,y,v) => [x+u*dz+v*dx,floor+y,z-u*dx+v*dz];
    if (open || metal)
      volumes.line(lamp(-2,3.5,-.22),lamp(2,3.5,-.22),.65,open ? [.18,1,.59] : [1,.53,.1],g.loop || g.wave===field.space ? .66 : .23);
    if (metal && open && !g.loop && g.side==='north')
      volumes.glint(lamp(0,2.73,WING_DEPTH-.28),3,[1,.3,.035],1.2);
  }
}

export function fieldModel(field, far=false) {
  const metal = field.key===FOUNDRY.key;
  return model(mesh => {
    const texture = keyOf(metal?'fn:rolled:128':'fn:sandstone:128'), sand = keyOf('fn:sandstone:128');
    for (const b of field.boxes) {
      if (far) {
        if (!['wall','floor','tower','kiln','bank','deck'].includes(b.field)) continue;
        const c = (metal ? steel : stone)[b.field];
        mesh.box((b.xMin+b.xMax)/2,(b.yMin+b.yMax)/2,(b.zMin+b.zMax)/2,
          b.xMax-b.xMin,b.yMax-b.yMin,b.zMax-b.zMin,c,tint(c,.72));
      } else surface(mesh,b,metal,b.hall===1 && b.field!=='container' ? sand : texture);
    }
    if (!far) (metal ? foundryArt : siltArt)(mesh,field);
  });
}

// This mesh and the landing solver sample the same spring nodes. A still
// trampoline uses one cached mesh, even while the rain is moving.
let rest;
export function foundryBed(state) {
  const moving = state?.heights ? state.active : !!state?.length;
  if (!moving && rest) return rest;
  const bed = model(({quad,tri}) => {
    const radius = FOUNDRY_MAT.half, n = 40;
    const point = (i,r) => {
      const a=i*TAU/n, x=r*Math.cos(a), z=r*Math.sin(a);
      return [x,trampolineHeight(state,x,z,FOUNDRY_MAT)+.012,z];
    };
    const center=point(0,0);
    let prev;
    for (const [r,c] of [[.44,ice],[.57,iron],[.66,ice],[1.06,blue],[1.46,blue],[1.82,blue],
        [1.91,ice],[2.08,blue],[2.17,rim],[radius,yellow]]) {
      const next=Array.from({length:n},(_,i)=>point(i,r));
      for (let i=0;i<n;i++) {
        const j=(i+1)%n;
        if (prev) quad(prev[i],next[i],next[j],prev[j],r===radius&&i%2?iron:c);
        else tri(center,next[i],next[j],c);
      }
      prev=next;
    }
  });
  if (!moving) rest=bed;
  return bed;
}
