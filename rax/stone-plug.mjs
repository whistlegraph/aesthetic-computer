import { model } from './paint.mjs';
import { stoneScale } from './bowl-surface.mjs';
import { bowlRay } from './skate-bowl.mjs';
import { STAGE_HALF } from './world.mjs';
import { FLOWER_BUTTON, HEADS_BUTTON } from './bank-stone.mjs';
import { ROCKET_BUTTON } from './raxette.mjs';
import { symbolSquares, SYMBOL_INKS } from './symbols.mjs';
import { sculpture } from './flower-cast.mjs';
import { resetAt } from './freaky-flower.mjs';
import { stoneSign } from './neon.mjs';

const stone = 0x888888;
export const STONE_INK = 0x686868;

export function band(quad, a, b, ink) {
  for (let i=0; i<a.length; i++) {
    const j = (i+1)%a.length;
    quad(a[i],a[j],b[j],b[i],typeof ink === 'function' ? ink(i) : ink);
  }
}

// Fit a flat inlay to the actual slope at the centre of this cell. Measure
// from the bank even when the interaction point sits in front of it (the
// ball goal). Positive depth points into the bowl, zero is the tangent.
// Every bank stone is a small button set in a whole flagstone. Its socket,
// carving, sign and window keep their drawn proportions at this size.
export const STONE_SCALE = .62;
export function stonePlane({x,y,z,edge}, k=STONE_SCALE) {
  const radius = Math.hypot(x,z), nx = x/radius, nz = z/radius;
  const {t,normal} = bowlRay({x:0,y,z:0},{x:nx,y:0,z:nz},STAGE_HALF,STAGE_HALF);
  const bx = nx*t, bz = nz*t, s = normal.y, c = Math.hypot(normal.x,normal.z);
  const metres = (u,v,d) => [bx+nz*u+nx*(s*v-c*d), y+c*v+s*d, bz-nx*u+nz*(s*v-c*d)];
  const point = (u,v,d) => metres(u*k,v*k,d);
  const local = ([a,b,f]) => {
    const h = (a-bx)*nx+(f-bz)*nz;
    return [((a-bx)*nz-(f-bz)*nx)/k, ((b-y)*c+h*s)/k, (b-y)*s-h*c];
  };
  const outline = edge.map(local);
  const rim = (scale,d) => outline.map(([u,v]) => point(u*scale*k,v*scale*k,d));
  return {point,local,rim,normal};
}

// The same grout, narrow bevel and grain as a neighbouring flagstone.
function grain(texture,points) {
  if (texture==null) return;
  return {texture,uv:points.map(([x,y,z])=>{
    const k=stoneScale(Math.hypot(x,z),y)/1.7;
    return [x*k,z*k];
  })};
}

// The mark takes the same texture and light as the rock underneath it.
export function stoneMesh(texture, build) {
  return model(({quad,tri})=>build({
    tri:(a,b,c,ink)=>tri(a,b,c,ink,grain(texture,[a,b,c])),
    quad:(a,b,c,d,ink)=>quad(a,b,c,d,ink,grain(texture,[a,b,c,d])),
  }));
}

export function stonePlug(button, socketDepth=.28, scale=STONE_SCALE) {
  const plane = stonePlane(button,scale), {point,rim,normal} = plane;
  // Leave room for the live climbing score and keep the flat mark just
  // clear of the face so the two planes never fight at a grazing angle.
  const inset=.925, faceDepth=-.032;
  const face = (u,v,relief=0) => point(u,v,faceDepth+relief);
  const mark = (u,v) => face(u,v,.005);
  const lip = rim(inset,faceDepth);
  function socket({quad,tri},texture) {
    const back = rim(inset,-socketDepth), center=point(0,0,-socketDepth);
    for (let i=0; i<lip.length; i++) {
      const j=(i+1)%lip.length;
      const pts=[button.edge[i],button.edge[j],lip[j],lip[i]];
      quad(...pts,[0x626262,0x626262,stone,stone],grain(texture,pts));
      quad(lip[i],lip[j],back[j],back[i],[0x444444,0x444444,0x191919,0x191919]);
      tri(center,back[i],back[j],0x111111);
    }
  }
  function plug(texture, carve, enabled=!!carve) {
    return stoneMesh(texture,({quad,tri}) => {
      const tint = enabled ? [0xa6c8bf,0x90b0a9,0x90b0a9] : [0x8b8b8b,stone,stone];
      for (let i=0; i<lip.length; i++)
        tri(face(0,0),lip[i],lip[(i+1)%lip.length],tint);
      if (enabled) {
        // A narrow mineral seam catches both the dark and bright sides of the bowl.
        const seam = rim(.892,faceDepth+.002);
        band(quad,rim(inset,faceDepth+.002),seam,0x546566);
        band(quad,seam,rim(.868,faceDepth+.002),0xb7d8ca);
      }
      carve?.({quad,tri,face,mark});
    });
  }
  function press(draw,mesh,amount) {
    const depth = -.065*amount;
    draw(mesh,normal.x*depth,normal.y*depth,normal.z*depth);
  }
  return {socket,plug,press,face,mark,rim,normal,plane};
}

// Raxball and Rocket Fight slide their marked stone behind its neighbour.
// Pull back first, then travel the full width along the bank at this bearing.
export function slidingLid(site,normal,lid,depth) {
  const r=Math.hypot(site.x,site.z), ux=site.z/r, uz=-site.x/r;
  const ends=site.edge.map(([x,,z])=>x*ux+z*uz);
  const width=Math.max(...ends)-Math.min(...ends)+.05;
  return (draw,open)=>{
    if (open>=1) return;
    const recess=Math.min(1,open*4)*depth, slide=Math.max(0,(open-.25)/.75)*width;
    draw(lid,ux*slide-normal.x*recess,-normal.y*recess,uz*slide-normal.z*recess);
  };
}

const heads = stonePlug(HEADS_BUTTON);
export const headsSocket = heads.socket;

// The wrist map's Red Head, cut into the stone. Colour it when in reach.
export function headsStone(texture) {
  const plain = heads.plug(texture);
  const icon = lit => heads.plug(texture, ({quad,mark}) => {
    symbolSquares('head',0xe63239,(x,y,ink) => {
      if (!lit && ink === SYMBOL_INKS.o) return;
      const s = .12, u = (x-4)*s, v = (4-y)*s;
      const color = lit ? ink : ink === SYMBOL_INKS.k ? 0x616161 : 0x747474;
      quad(mark(u,v),mark(u+s,v),mark(u+s,v-s),mark(u,v-s),color);
    });
  });
  const idle = icon(false), ready = icon(true);
  stoneSign('flying-heads',heads.plane,[idle,ready],[ready],{pitch:.12});
  return (draw,enabled,near,active) => {
    if (!enabled) return draw(plain,0,0,0);
    heads.press(draw,near ? ready : idle,active ? 1 : 0);
  };
}

const south = stonePlug(FLOWER_BUTTON);
export const flowerSocket = south.socket;

const southwest = stonePlug(ROCKET_BUTTON,1.3);
export const rocketSocket = southwest.socket;

export function rocketStone(texture) {
  const plain = southwest.plug(texture);
  // Like the heads panel, the carving takes on colour within reach.
  const icon = lit => southwest.plug(texture,({tri,quad,mark})=>{
    const hull=lit ? 0xe5f4ff : STONE_INK, fins=lit ? 0xff3969 : STONE_INK;
    const point = (x,y)=>mark(.8*x+.6*y-.05,.8*y-.6*x);
    tri(point(-.18,.38),point(.18,.38),point(0,.7),fins);
    for (const side of [-1,1]) {
      const p = (x,y)=>point(side*x,y);
      // Fit the visor and each eye into the same flat inlay as the hull.
      const band=(y,w,v,h,ink)=>quad(p(0,y),p(w,y),p(h,v),p(0,v),ink);
      const glass=lit ? 0x211c48 : 0x545454;
      band(.38,.18,.26,.22,hull);
      band(.26,.22,.20,.23,glass);
      quad(p(0,.20),p(.058,.20),p(.04,.10),p(0,.10),glass);
      quad(p(.058,.20),p(.106,.20),p(.088,.10),p(.04,.10),lit ? 0x69ffef : 0x767676);
      quad(p(.106,.20),p(.23,.20),p(.24,.10),p(.088,.10),glass);
      band(.10,.24,.04,.24,glass);
      band(.04,.24,-.17,.208,hull);
      band(-.17,.208,-.22,.20,lit ? 0x4aedef : STONE_INK);
      band(-.22,.20,-.27,.19,hull);
      tri(p(.231,-.02),p(.19,-.27),p(.45,-.43),fins);
    }
    quad(point(-.12,-.27),point(.12,-.27),point(.16,-.36),point(-.16,-.36),lit ? 0x263953 : STONE_INK);
    tri(point(-.11,-.43),point(.11,-.43),point(0,-.71),lit ? 0xffc32e : STONE_INK);
  });
  const idle=icon(false), ready=icon(true);
  stoneSign('rocket',southwest.plane,[idle,ready],[ready],{pitch:.08});
  const panel = (draw,duel,enabled=true,near=false) => {
    if (!enabled) return draw(plain,0,0,0);
    const active=duel?.kind==='rocket' && !duel.result;
    southwest.press(draw,near || active ? ready : idle,active ? 1 : 0);
  };
  // Leave the sights behind the lid until it slides clear.
  panel.slide = slidingLid(ROCKET_BUTTON,southwest.normal,ready,.12);
  return panel;
}

export function flowerStone(texture) {
  const plain = south.plug(texture);
  // Only the letters of FF 0 sit entirely in front of the signboard.
  const sign = south.plug(texture, ({tri,mark}) => {
    for (const {points,indices} of sculpture(0).sign) {
      if (points.some(([,,z])=>z<=.24)) continue;
      const v=points.map(([x,y])=>mark(-2.1*x+.05,2.1*y-.27));
      for (let i=0;i<indices.length;i+=3)
        tri(v[indices[i]],v[indices[i+1]],v[indices[i+2]],STONE_INK);
    }
  });
  stoneSign('flower',south.plane,[sign],[sign],{pitch:.038});
  return (draw,flower,time,enabled = true) => {
    if (!enabled) return draw(plain,0,0,0);
    const t = flower ? Math.max(0, Math.min(1,(time-flower.startedAt)*6,(resetAt(flower)-time)*4)) : 0;
    south.press(draw,sign,t);
  };
}
