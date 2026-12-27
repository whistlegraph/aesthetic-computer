import { shopCentre, shopPose } from './gib-place.mjs';
import { drawMarquee } from './laklok-marquee.mjs';
import { gate, showroom, swimAxes, tables } from './midlife.mjs';
import { model, smallWidth, tint } from './paint.mjs';
import { rack, realTees, virtualTees, shopName } from './gib-t-product.mjs';
import { isReal, REAL_MARK, VIRTUAL_MARK } from './gib-kind.mjs';
import { mirrorMeshes } from './gib-mirror.mjs';
import { mockup } from './gib-models.mjs';
import { raxMark } from './rax-mark.mjs';
import { screen } from './project.mjs';
import { keyOf } from './texture-keys.mjs';

const {width,ceiling,end,exit}=showroom, floor=exit.y;
const water={deep:0x041937,shade:0x09537e,accent:0x16a9e7,glow:0x81f7ff,sky:0xb8efff,glass:0x649dcc};
const air={deep:0x320e2b,shade:0x98123f,accent:0xf6374b,glow:0xffb46a,sky:0xffe6d3,glass:0xed8293};

// Virtual things stand on one side of the aisle, real ones on the other.
// The shirt and glasses have their own tables. Pop shares the keyboard's.
export const pop={sku:'pop',name:'Pop',hex:'#ff387b'};
export const handleColors={sku:'handle-colors',name:'Handle colors',hex:'#b778f8'};
export const sunglasses={sku:'sunglasses',name:'Sunglasses',hex:'#151325'};
// The @handle tees hang on the wall over their side's tables, facing the
// aisle: all five to wear, and across from them the ones that are printed.
const sides={virtual:-tables[0].side, real:-tables[1].side};
const wall={x:width-.2,y:floor+1.98,z:gate.z+1.6,step:1.52};
export const exhibits=[...rack,pop,handleColors,sunglasses,...virtualTees,...realTees].map((item,index)=>{
  if(item.tee) {
    const side=isReal(item) ? sides.real : sides.virtual, row=isReal(item) ? realTees : virtualTees;
    return {item,index,wall:true,x:side*wall.x,y:wall.y,z:wall.z+wall.step*row.indexOf(item),yaw:side*Math.PI/2};
  }
  const table=tables[isReal(item) ? 1 : item===sunglasses ? 2 : 0];
  const x=-table.x+(item===pop ? -.66 : item===handleColors ? .45 : item===sunglasses ? -.3 : .24);
  const z=table.z+(item===pop ? -.24 : item===handleColors ? .08 : 0);
  return {item,index,table,x,y:floor+table.height,z,yaw:-table.side*(.16+.07*Math.abs(x))};
});

export function samples(keys=[],handle,picture) {
  return exhibits.map(({item,index})=>mockup(item,keys[index],handle,item.tee && picture?.(item)));
}

// White stock labels on the front edge. Render their fine print only
// within reading distance.
function nameplate(item) {
  return model(({rect,small})=>{
    const name=shopName(item), unit=Math.min(.015,.86/smallWidth(name));
    const width=Math.max(.52,unit*smallWidth(name)+.08);
    rect(-width/2,-.068,0,width,.136,0xfffcf7);
    small(name,0,.04,-.004,unit,0x202733);
  });
}

const top=model(({box,quad})=>{
  const {width:w,depth:d,height:h}=tables[0];
  const wood=0xd49c65, edge=0xae744a;
  // Wide mitred oak ends, a light underside and a recessed apron.
  for(const s of [-1,1]) {
    box(s*(w/2-.13),.36,0,.15,.72,d-.25,wood,edge,0xf0c58e);
    box(s*(w/2-.13),.025,0,.153,.05,d-.2,0x996139,0x75492e);
  }
  box(0,h-.166,0,w-.38,.092,d-.38,edge,0x9c5d3d,edge);
  box(0,h-.072,0,w,.144,d,0xe2ae75,0xc89259,0xf4cf96);
  for(let i=0;i<9;i++) {
    const z=-d/2+(i+.5)*d/9;
    const k=[.98,.95,.99,.97,1][i%5];
    const front=tint(0xffd99c,k), back=tint(0xffdea9,k);
    const p=(s,t)=>[s*w/2,h+.001,z+t*d/18];
    quad(p(-1,-1),p(1,-1),p(1,1),p(-1,1),[front,front,back,back]);
  }
  // Contact shadow and two softer edges on the stone.
  for(let i=0;i<3;i++) {
    const x=w/2-.04+i*.122,z=d/2-.06+i*.136,y=.005-i*.0015;
    quad([-x,y,-z],[x,y,-z],[x,y,z],[-x,y,z],[0x9f9d98,0xb6b5b1,0xcbcac8][i]);
  }
});
const shadow=model(({quad})=>{
  for(let i=0;i<16;i++) {
    const p=(j,r)=>[r*Math.cos(j*Math.PI/8),.004,.47*r*Math.sin(j*Math.PI/8)+.042];
    quad(p(i,0),p(i+1,0),p(i+1,.43),p(i,.43),[0xb38356,0xb38356,0xeac38b,0xeac38b]);
  }
});

function glass({quad,box},palette) {
  const {sky,glass,shade,accent}=palette;
  // Thin aluminium frames with a coloured horizon visible behind the glass.
  for(const side of [-1,1]) {
    const x=side*width;
    const pane=(z,y,u,v,c,d=c,inset=0)=>{
      const at=(a,b)=>[x-side*inset,b,a];
      quad(at(z,y),at(u,y),at(u,v),at(z,v),[c,c,d,d]);
    };
    pane(gate.z,floor,end,.38,glass,sky);
    pane(gate.z,.38,end,ceiling,sky,accent);
    for(let i=0;gate.z+i*1.5<end;i++) {
      const a=gate.z+i*1.5, b=Math.min(end,a+1.5);
      const peak=t=>-.44+.39*Math.sin(t*.82+side)+.23*Math.sin(t*1.61);
      quad([x-side*.01,floor,a],[x-side*.01,floor,b],[x-side*.01,peak(i+1),b],
        [x-side*.01,peak(i),a],[shade,shade,glass,glass]);
    }
    for(let z=gate.z+.08;z<end;z+=2.2) {
      box(x,floor+2.4,z,.118,4.8,.065,0xbcc8d1,0xf4f9fb);
      if(z+2.2<end) {
        const pt=(a,b)=>[x-side*.018,b,a];
        quad(pt(z+.07,ceiling),pt(z+.49,ceiling),pt(z+2.05,.31),pt(z+1.89,.31),
          [glass,glass,0xe6f6fc,sky]);
      }
    }
    const mid=(end+gate.z)/2, length=end-gate.z;
    box(x,floor+.18,mid,.22,.36,length,0xdcdadb,0xf2efeb,0xfffdf7);
    box(x,ceiling-.16,mid,.2,.32,length,0xb2b8bd,0xeeeae6);
    box(x-side*.06,ceiling-.342,mid,.08,.05,length,accent);
  }
}

// A board hung over each side of the aisle, clear of the tees below it.
function sign({box,small},side) {
  const real=side===sides.real, x=side*2.9, y=floor+3.2, z=gate.z+6.4;
  const board=real?0x7a4a26:0x0d1225, ink=real?0xffe9c9:0x9ef1d9;
  for(const s of [-1,1]) box(x+s*.9,(ceiling+y+.31)/2,z+.03,.03,ceiling-y-.31,.03,0xb0b8bd,0xdfe5e8);
  box(x,y,z+.03,2.5,.62,.05,board,tint(board,.7),ink);
  small((real?REAL_MARK:VIRTUAL_MARK)+' '+(real?'Real':'Virtual'),-x,y+.02,z-.004,.031,ink);
  small(real?'comes in a box':'worn in rax',-x,y-.24,z-.004,.015,ink);
}

function gallery(palette) {
  return model(m=>{
    const {quad,box,rect}=m;
    glass(m,palette);
    const mid=(gate.z+end)/2, length=end-gate.z;
    // A pale stone floor with flush joints. Terminate the tiling at the
    // exit apron so the physical opening is clear all the way through.
    const apron=exit.z-3.4;
    const tile=(x,z,u,v,y,c)=>quad([x,y,z],[u,y,z],[u,y,v],[x,y,v],c);
    tile(-width,gate.z,width,apron+.08,floor-.006,0xbabfc0);
    for(let i=0;i<15;i++) for(let j=-3;j<3;j++) {
      const z=gate.z+i*(apron-gate.z)/15, x=j*width/3;
      const edge=j===-3 || j===2, inside=j===-1 || j===0;
      // Oak boards under the real things, a lit grid under the virtual ones.
      const real=Math.sign(j+.5)===sides.real, odd=(i+j)&1;
      const a=inside?0xf7f6f0:real?(edge?0xd9b17f:0xe6c08e):odd?0xa9ecdd:0xc9f6ea;
      const b=inside?0xe3e3df:real?(edge?0xc89b69:0xd8ae7a):odd?0x8fd9ca:0xb4e8dc;
      tile(x+.007,z+.008,x+width/3-.007,z+(apron-gate.z)/15-.008,floor,[a,a,b,b]);
    }
    // The floor inlays point towards the only way back to the bowl.
    for(const depth of new Set(tables.map(t=>t.z))) for(const x of [-1,1]) {
      const z=depth-1.8;
      quad([0,floor+.009,z+.17],[x*.253,floor+.009,z],[x*.253,floor+.009,z-.076],
        [0,floor+.009,z+.09],palette.accent);
    }
    tile(-width,gate.z,width,end,ceiling,0xc9cfd1);
    for(const side of [-1,1]) sign(m,side);
    for(let j=-2;j<=2;j++) for(let i=0;i<10;i++) {
      const dx=width*2/5,dz=length/10,x=j*dx,z=gate.z+i*dz;
      tile(x-dx/2+.036,z+.041,x+dx/2-.036,z+dz-.041,ceiling-.018,
        j===0 || Math.abs(j)===2?0xf3f5f4:0xffffff);
    }
    for(const s of [-1,1]) {
      box(1.08*s,ceiling-.03,mid,.056,.043,length,0xacb1b3,0xaab1b4);
      box(1.08*s,ceiling-.062,mid,.038,.027,length,0xffffff);
    }
    quad([-width,floor,end],[width,floor,end],[width,ceiling,end],[-width,ceiling,end],
      [0xd1d2d1,0xd1d2d1,0xffffff,0xffffff]);
    for(const s of [-1,1]) {
      box(s*(width-.3),.75,end-.08,.53,4.8,.15,palette.accent,palette.shade);
      box(s*(width-.63),.75,end-.08,.056,4.8,.15,palette.accent);
    }
    const mark=raxMark({glitch:0,shadow:false});
    const u=3.4/mark.w;
    for(const {x,y} of mark.pixels)
      rect((mark.w/2-x-1)*u+.024,.28+(mark.h/2-y)*u,end-.05,u,u,0xafb3bc);
    for(const {x,y,color} of mark.pixels)
      rect((mark.w/2-x-1)*u,.32+(mark.h/2-y)*u,end-.086,u,u,parseInt(color.slice(1),16));
    for(const s of [-1,1])
      quad([0,-1.11,end-.084],[s*.37,-.84,end-.084],[s*.37,-.68,end-.084],[0,-.95,end-.084],palette.accent);
  });
}

function apron(palette) {
  return model(({quad})=>{
    const {x,y,z,radius}=exit;
    const corners=[[-width,z-3.4],[width,z-3.4],[width,end],[-width,end]];
    const bands=[[0,0xffffff],[.07,palette.glow],[.16,palette.accent],[.28,palette.shade],[.34,0xabaeb0],[.6,0xf3f3ed]];
    for(let i=0;i<4;i++) for(let j=0;j<24;j++) {
      const point=(t,r,depth=0)=>{
        const a=corners[i],b=corners[(i+1)%4];
        const u=a[0]+(b[0]-a[0])*t/24,v=a[1]+(b[1]-a[1])*t/24;
        if(r===undefined) return [u,y,v];
        const angle=Math.atan2(v-z,u+x);
        return [-x+r*Math.cos(angle),y-depth,z+r*Math.sin(angle)];
      };
      for(let k=0;k<bands.length;k++) {
        const [r,c]=bands[k], [next,d]=bands[k+1]||[undefined,0xe6e7e5];
        const a=radius+r, b=next===undefined ? undefined : radius+next;
        quad(point(j,a),point(j+1,a),point(j+1,b),point(j,b),[c,c,d,d]);
      }
      const wall=(depth,next,c,d)=>quad(point(j,radius,depth),point(j+1,radius,depth),
        point(j+1,radius,next),point(j,radius,next),[c,c,d,d]);
      wall(0,.44,palette.glow,palette.accent);
      wall(.44,2.7,palette.shade,palette.deep);
      wall(2.7,18,palette.deep,palette.sky);
      for(const h of [1.1,2.1,3.6,5.4,8.2,12.6]) wall(h,h+.035,palette.glow,palette.accent);
    }
  });
}

// The actual holes supply the missing "o". The exit lettering rises
// slightly off the stone so it can still be read from eye level.
function letters(top,left,right,unit,ink,edge,tilt=false) {
  const mesh=model(({text})=>{
    const half=word=>(6*word.length-1)*unit/2;
    function label(x,y,z,color) {
      if(top) text(top,x,y+2.2,z,.125,color);
      text(left,x-1.25-half(left),y+3.5*unit,z,unit,color);
      text(right,x+1.25+half(right),y+3.5*unit,z,unit,color);
    }
    label(.02,-.04,-.012,edge);
    label(0,0,-.019,ink);
  });
  if(tilt) for(let i=0;i<mesh.length;i+=6) {
    const y=mesh[i+1];
    mesh[i+2]-=.36*(y+.4);
  }
  return mesh;
}

function entry(palette) {
  const {radius:r,z}=gate;
  return model(({quad})=>{
    const bands=[[r,0xffffff],[r+.05,palette.glow],[r+.12,palette.accent],
      [r+.19,palette.shade],[r+.25,palette.glow],[r+.27,palette.accent],
      [r+.6,palette.shade],[r+2.1,palette.deep],[38,palette.deep]];
    const point=(i,radius)=>{
      const a=i*Math.PI/48;
      return [-gate.x+radius*Math.cos(a),radius*Math.sin(a),z];
    };
    for(let i=0;i<96;i++) for(let j=1;j<bands.length;j++) {
      const [a,c]=bands[j-1],[b,d]=bands[j];
      quad(point(i,a),point(i+1,a),point(i+1,b),point(i,b),[c,c,d,d]);
    }
  });
}

const rooms=new Map();
function interior(palette) {
  if(!rooms.has(palette)) rooms.set(palette,{
    entry:entry(palette), gallery:gallery(palette), floor:apron(palette),
    shop:letters('gib','sh','p',.184,0xffffff,palette.accent),
    // The mark on the end wall supplies "rax".
    bowl:letters(null,'b','wl',.106,palette.deep,palette.glow,true),
    mote:model(({box})=>box(0,0,0,.033,.037,.033,palette.glow)),
    back:model(({quad})=>quad([-width,ceiling,gate.z],[width,ceiling,gate.z],
      [width,floor,gate.z],[-width,floor,gate.z],[palette.sky,palette.sky,palette.glass,palette.glass])),
  });
  return rooms.get(palette);
}

const bounds=new WeakMap();
function hitBox(p,mesh,x,y,z,yaw) {
  let corners=bounds.get(mesh);
  if(!corners) {
    const lo=[Infinity,Infinity,Infinity],hi=[-Infinity,-Infinity,-Infinity];
    for(let i=0;i<mesh.length;i+=6) for(let j=0;j<3;j++) {
      lo[j]=Math.min(lo[j],mesh[i+j]);
      hi[j]=Math.max(hi[j],mesh[i+j]);
    }
    corners=Array.from({length:8},(_,i)=>lo.map((v,k)=>i&(1<<k)?hi[k]:v));
    bounds.set(mesh,corners);
  }
  let left=Infinity,right=-Infinity,top=-Infinity,bottom=Infinity,depth=Infinity;
  const c=Math.cos(yaw),s=Math.sin(yaw);
  for(const [u,v,w] of corners) {
    const a=p.project(x+c*u+s*w,y+v,z-s*u+c*w);
    if(!a) return null;
    left=Math.min(left,a.x); right=Math.max(right,a.x);
    top=Math.max(top,a.y); bottom=Math.min(bottom,a.y);
    depth=Math.min(depth,a.depth);
  }
  if(left>=1 || right<=-1 || top<=-1 || bottom>=1) return null;
  return {left,right,top,bottom,depth};
}

let blanks;
function drawTables(p,state,display,plates,wearingPop) {
  const meshes=display?.meshes ?? (blanks??=samples());
  if(display) display.hits.length=0;
  for(const t of tables) p.draw(top,-t.x,floor,t.z);
  for(const sample of exhibits) {
    const {table,index,item,x,y,z,yaw}=sample;
    // Keep the other exhibits' indices stable across a purchase.
    if (item===pop && wearingPop) continue;
    const mesh=meshes[index];
    if(!sample.wall) p.draw(shadow,x,y,z,yaw);
    p.draw(mesh,x,y,z,yaw);
    const distance=Math.hypot(state.x+x,state.z-z);
    if(distance<(sample.wall || item===sunglasses ? 8.3 : 6.5)) {
      if (plates && !sample.wall) p.draw(sample.plate??=nameplate(item),x,y-.07,table.z-table.depth/2-.004);
      if(display && state.phase==='hall')
        display.hits[index]=hitBox(p,mesh,x,y,z,yaw);
    }
  }
}

// A private film covers the back-wall mark, between the ticker and exit.
export const gibScreen=keyOf('fn:gib-screen');
const filmW=7.2, filmH=2.72, filmY=floor+1.93, filmZ=end-.24;
const corners=[[1,1],[-1,1],[-1,-1],[1,-1]].map(([x,y])=>[x*filmW/2,y*filmH/2,0]);
const screens=[false,true].map(flip=>screen(model(({quad})=>{
  quad(...corners,0xffffff,{texture:gibScreen,uv:flip?[[0,1],[1,1],[1,0],[0,0]]:undefined});
})));
const bezel=model(({box,quad})=>{
  box(0,0,.065,filmW+.2,filmH+.2,.11,0x101521,0x29354a);
  box(0,0,.125,filmW+.26,filmH+.26,.025,0x657080);
  const y=-filmH/2-.2;
  for (const s of [-1,1])
    quad([0,y-.22,0],[s*.36,y+.01,0],[s*.36,y+.13,0],[0,y-.1,0],0x101521);
});

function drawFilm(p,display,now,still,projectFilm) {
  if (display.reflected) {
    // The wall film in the mirror is the picture the eye's pass just made.
    if (display.flip!==undefined) {
      p.draw(bezel,0,filmY,filmZ);
      p.draw(screens[+display.flip],0,filmY,filmZ);
    }
    return;
  }
  display.flip=undefined;
  display.screenHit=hitBox(p,screens[0],0,filmY,filmZ,0);
  if (!display.screenHit && !corners.some(([x,y])=>{
    const point=p.project(x,y+filmY,filmZ);
    return point && Math.abs(point.x)<1 && Math.abs(point.y)<1;
  })) return;
  const flip=display.flip=projectFilm(display.reel,now,still,filmW/filmH);
  p.draw(bezel,0,filmY,filmZ);
  p.draw(screens[+flip],0,filmY,filmZ);
}

// Keep the game's own camera, including prediction, lens, aspect and
// interpolation. Translate the gallery and all hit tests by the same amount.
// `mirror`: true draws the live glass, false a plain silvered one.
export function drawShop(projector,body,display,marquee,now,still,projectFilm,mirror=false) {
  const state=shopPose(body,display?.kind);
  const room=interior(state.kind==='air'?air:water);
  const p={
    draw:(mesh,x=0,y=0,z=0,...rest)=>projector.draw(mesh,x,y-floor,z-shopCentre,...rest),
    project:(x,y,z)=>projector.project(x,y-floor,z-shopCentre),
  };
  p.draw(room.gallery);
  p.draw(room.floor);
  p.draw(room.back);
  if (display?.reel && projectFilm) drawFilm(p,display,now,still,projectFilm);
  p.draw(room.bowl,-exit.x,exit.y,exit.z,Math.atan2(state.x-exit.x,exit.z-state.z),Math.PI/2,exit.radius);
  drawTables(p,state,display,false,body.pop);
  if (!display?.reflected) drawMirror(p,mirror);
  if (marquee) drawMarquee(p,state,marquee,now,still);
}

function drawMirror(p,live) {
  const m=mirrorMeshes();
  p.draw(m.frame,0,floor,shopCentre);
  p.draw(live ? m.live : m.plain,0,floor,shopCentre);
}

// What the glass sees, through `draw`. It has no targets of its own, and
// takes the samples and the film from the eye's display.
export function reflectShop(draw,body,display,marquee,now,still) {
  drawShop({draw,project:()=>null},body,{kind:display?.kind,meshes:display?.meshes,reel:display?.reel,flip:display?.flip,
    hits:[],reflected:true},marquee,now,still,()=>false);
}

const smooth=t=>t*t*(3-2*t);
const unit=t=>Math.max(0,Math.min(1,t));
export function drawMidlife(p,state,aspect,time,still,look=state,display=null,wearingPop=false) {
  p.look();
  p.planet=0;
  p.shiftX=p.shiftY=0;
  const {x,y,z,phase}=state, eye={x:-x,y,z};
  const outside=phase==='sink'||phase==='fall'||(phase==='return' && z<gate.z);
  const room=interior(state.kind==='air'?air:water);
  const dx=exit.x-x,dz=exit.z-z,distance=Math.hypot(dx,dz);
  const heading=swimAxes(look.yaw).forward;
  const facing=(dx*heading.x+dz*heading.z)/Math.max(1,distance);
  const falling=phase==='pull' || phase==='exit' || (phase==='return' && !outside);
  const near=falling ? 1 : smooth(unit(Math.min((8-distance)/4,3*facing-2)));
  const inside=smooth(unit((z-gate.z)/2));
  const dip=falling && !still ? 48*smooth(unit(-y/4)) : 0;
  const pitch=Math.max(-89,(look.pitch||0)-inside*(7+near*17)-dip);
  const {forward:f}=swimAxes(look.yaw,pitch);
  const wide=Math.atan(Math.max(1.22,1.34/Math.max(1,aspect)))*360/Math.PI;
  const fov=69+inside*8+(wide-77)*near;
  p.camera(eye,{x:eye.x-f.x,y:y+f.y,z:z+f.z},aspect,0,fov);
  p.draw(room.gallery);
  p.draw(room.floor);
  if(outside) {
    p.draw(room.entry);
    p.draw(room.shop,-gate.x,0,gate.z,0,0,gate.radius);
    const t=still ? 0 : time;
    for(let i=0;i<76;i++) p.draw(room.mote,12*Math.sin(i*17),
      ((i*3.73+t*.24)%18)-9,(i*7.13%22)-11);
  } else p.draw(room.back);
  if(!outside && y>exit.y) {
    const yaw=falling ? -(look.yaw||0)*Math.PI/180 : Math.atan2(-dx,dz);
    p.draw(room.bowl,-exit.x,exit.y,exit.z,yaw,Math.PI/2,exit.radius);
  }
  drawTables(p,state,display,true,wearingPop);
  drawMirror(p,false);
}
