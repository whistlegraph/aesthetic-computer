import { placement, proof, rack, gibT, orderable, gearWidth } from './gib-t-product.mjs';
import { drawPop, POP_COST } from './pop.mjs';
import { keyOf } from './textures.mjs';
import { model, smallWidth } from './paint.mjs';
import { drawSpans, hintSpans, smallSpanWidth } from './highlight.mjs';
import { joinPatchNight, joinPatchQr, labelFuzz, drawQr } from './hud.mjs';
import { raxMarkTiny } from './rax-mark.mjs';
import { qrcode, ErrorCorrectLevel } from './qr.mjs';
import { gate, chamber, shaft, swimAxes, pullSeconds } from './midlife.mjs';

// The real opening supplies the o on both sides. One unit is its radius.
function holeLetters(top,left,right,unit,ink,shadow) {
  return model(({text})=>{
    function label(x,y,z,color) {
      // text() centres each run. Leave a quarter radius clear on each side.
      const half=word=>(6*word.length-1)*unit/2;
      text(top,x,y+2.2,z,.125,color);
      text(left,x-1.25-half(left),y+3.5*unit,z,unit,color);
      text(right,x+1.25+half(right),y+3.5*unit,z,unit,color);
    }
    label(.02,-.04,-.006,shadow);
    label(0,0,-.012,ink);
  });
}
const swimShop=holeLetters('gib','sh','p',.21,0xe1fff0,0x10a2c4);
const fallShop=holeLetters('gib','sh','p',.135,0xfffcda,0xff2555);
const swimBowl=holeLetters('rax','b','wl',.18,0xe1fff0,0x10a2c4);
const fallBowl=holeLetters('rax','b','wl',.12,0xfff4c2,0xff4736);
// Tip each line up from its foot so it reads from walking height.
for(let i=0;i<fallBowl.length;i+=6) {
  const y=fallBowl[i+1];
  fallBowl[i+2]-=y>1 ? .57*(y-1.36) : .35*(y+.38);
}

// Ease out to a wider lens when facing an opening at close range.
function holeFov(normal,aspect,amount) {
  const fov=Math.atan(Math.max(1.22,1.34/Math.max(1,aspect)))*360/Math.PI;
  return normal+(fov-normal)*amount*amount*(3-2*amount);
}

// A single opening seen from both sides. Fade the light into the wall.
const threshold = model(({quad})=>{
  const {radius:r,z} = gate;
  const bands = [
    [r,0xe1fff0], [r+.064,0xbef7e9], [r+.08,0x488895],
    [r+.32,0x15445b], [r+1.8,0x072238], [32,0x031529],
  ];
  const point = (i,radius) => {
    const a = i*Math.PI/48;
    return [-gate.x+radius*Math.cos(a),radius*Math.sin(a),z];
  };
  for(let i=0;i<96;i++) for(let j=1;j<bands.length;j++) {
    const [a,c] = bands[j-1], [b,d] = bands[j];
    quad(point(i,a),point(i+1,a),point(i+1,b),point(i,b),[c,c,d,d]);
  }
});

const room = model(({quad})=>{
  const {width:w,height:h,end} = chamber;
  const z=gate.z, deep=0x042336, light=0x217487;
  const wall = (a,b,c,d)=>quad(a,b,c,d,[light,light,deep,deep]);
  wall([-w,h,end],[w,h,end],[w,-h,end],[-w,-h,end]);
  for (const x of [-w,w]) wall([x,h,z],[x,h,end],[x,-h,end],[x,-h,z]);
  quad([-w,h,z],[w,h,z],[w,h,end],[-w,h,end],0x318594);
  quad([-w,-h,z],[w,-h,z],[w,-h,end],[-w,-h,end],0x093249);
});
const mote = model(({box})=>box(0,0,0,.03,.03,.03,0x4c8796));

// Warm light falls through the ceiling. The second hole opens onto the
// sky. Connect each rim to the four corners without a hidden solid floor.
function deckWithHole(hole, outside) {
  return model(({quad})=>{
    const {x,y,z,radius} = hole;
    const wide=outside ? 38 : shaft.width;
    const near=outside ? -38 : shaft.back, far=outside ? 38 : shaft.end;
    const corners=[[-wide,near],[wide,near],[wide,far],[-wide,far]];
    const point=(a,r)=>[-x+r*Math.cos(a),y,z+r*Math.sin(a)];
    const edge=(side,i)=>{
      const a=corners[side], b=corners[(side+1)%4], t=i/24;
      return [a[0]+t*(b[0]-a[0]),y,a[1]+t*(b[1]-a[1])];
    };
    const bands=outside
      ? [[0,0xfffcda],[.08,0xffd45a],[.16,0xff4736],[.31,0xdb1758],[.72,0x77163e],[1.32,0x300e31]]
      : [[0,0xfff4c2],[.07,0xffc988],[.13,0xff7542],[.26,0xab284b],[.61,0x631b4e],[1,0x321634]];
    for(let k=0;k<4;k++) for(let i=0;i<24;i++) {
      const a=edge(k,i), b=edge(k,i+1);
      const angle=p=>Math.atan2(p[2]-z,p[0]+x);
      const row=p=>bands.map(([r])=>point(angle(p),radius+r)).concat([p]);
      const A=row(a), B=row(b);
      for(let j=0;j<bands.length;j++){
        const c=bands[j][1], d=bands[j+1]?.[1] ?? 0x130d24;
        quad(A[j],B[j],B[j+1],A[j+1],[c,c,d,d]);
      }
      const lip=p=>[p[0],y-.36,p[2]];
      quad(A[0],B[0],lip(B[0]),lip(A[0]),[0xffb74d,0xffb74d,0xba175a,0xba175a]);
    }
  });
}
const ceiling=deckWithHole(shaft.entry,true), floor=deckWithHole(shaft.exit,false);
const walls=model(({quad,box})=>{
  const {width:w,end,back,exit:{y}}=shaft;
  const panel=(a,b)=>quad([a[0],0,a[1]],[b[0],0,b[1]],[b[0],y,b[1]],[a[0],y,a[1]],
    [0x5f123e,0x5f123e,0x120c22,0x120c22]);
  panel([-w,end],[w,end]);
  panel([-w,back],[w,back]);
  for(const x of [-w,w]) {
    panel([x,back],[x,end]);
    for(let z=back+.6;z<end;z+=2)
      box(x,-3.6,z,.12,7.17,.075,0x762352,0xe03854,0x462043);
  }
  for(let i=0;i<3;i++) {
    const d=3.8+i*.47, color=[0xffb967,0xfb484c,0x982848][i];
    for(const side of [-1,1]) box(side*d,-3.6,end-.09,.052,6.2,.052,color);
  }
});
const ember=model(({box})=>box(0,0,0,.024,.083,.024,0xffbb52,0xff512c,0xffdd86));

// Three rows above the ticker. Keep the touch targets in the same plane
// as the products, even when a player looks across the wall at an angle.
function drawRack(p,display,room,t) {
  if(!display) return;
  const dry=room===shaft, z=room.end-.48;
  const heights=dry ? [-1.43,-3.23,-4.74] : [2.64,.55,-1.26];
  display.meshes.forEach((mesh,i)=>{
    const row=Math.floor(i/4), count=Math.min(4,rack.length-row*4);
    const x=((count-1)/2-i%4)*room.width*.45, y=heights[row];
    const item=rack[i], aspect=item.aspect || 1;
    const h=(dry ? 1 : 1.17)*(item.color ? 1.98 : 1.29);
    const w=item.color ? h*1.11 : h*aspect;
    const scale=w/(item.color ? 7.7 : aspect>1.8 ? 7.5 : 5.5);
    p.draw(mesh,x,y+.035*Math.sin(t*.9+i*2),z,0,0,scale);
    const corners=[p.project(x+w/2,y+h/2,z),p.project(x-w/2,y+h/2,z),
      p.project(x+w/2,y-h/2,z),p.project(x-w/2,y-h/2,z)];
    if(corners.some(c=>!c)) { display.hits[i]=null; return; }
    const xs=corners.map(c=>c.x), ys=corners.map(c=>c.y);
    display.hits[i]={left:Math.min(...xs),right:Math.max(...xs),bottom:Math.min(...ys),top:Math.max(...ys)};
  });
}

function drawFall(p,s,aspect,time,look,display) {
  const {entry,exit}=shaft;
  const t=Math.min(1,Math.max(0,(s.y+5)/6));
  const tilt=t*t*(3-2*t);
  const pitch=Math.max(-89,(look.pitch||0)-54*tilt);
  const {forward:f}=swimAxes(look.yaw,pitch);
  const eye={x:-s.x,y:s.y,z:s.z};
  // Keep the name in frame from the ledge, then ease back to the room's lens.
  const entryFov=Math.max(84,Math.atan(1.5/Math.max(1,aspect))*360/Math.PI);
  const dx=exit.x-s.x,dz=exit.z-s.z, distance=Math.hypot(dx,dz);
  const facing=(dx*f.x+dz*f.z)/Math.max(1,distance);
  const nearExit=s.y<entry.y ? Math.max(0,Math.min(1,5-distance,3*facing-2)) : 0;
  const fov=holeFov(78,aspect,nearExit);
  p.camera(eye,{x:eye.x-f.x,y:s.y+f.y,z:s.z+f.z},aspect,0,fov+(entryFov-fov)*tilt);
  p.draw(ceiling);
  if(s.y>entry.y) p.draw(fallShop,-entry.x,entry.y,entry.z,0,Math.PI/2,entry.radius);
  p.draw(walls);
  p.draw(floor);
  // The exit can be approached from any side, including from the rack.
  if(s.phase==='hall' || (s.phase==='exit' && s.y>exit.y))
    p.draw(fallBowl,-exit.x,exit.y,exit.z,Math.atan2(-dx,dz),Math.PI/2,exit.radius);
  drawRack(p,display,shaft,time);
  for(let i=0;i<104;i++){
    const h=(i*4.37+time*(.52+.08*(i%7)))%18-9;
    p.draw(ember,5.9*Math.cos(i*1.31),h,-3+i*3.95%15,0,0,.34+(i%9)*.09);
  }
}

export function drawMidlife(p, state, aspect, time, still, look = state, display = null) {
  p.look();
  p.planet=0;
  p.shiftX=p.shiftY=0;
  if (state.kind==='air') return drawFall(p,state,aspect,still?0:time,look,display);
  const {x,y,z} = state;
  const eye = {x:-x,y,z};
  const pull = still ? 0 : (state.pull || 0)/pullSeconds;
  const tilt = pull*pull*(3-2*pull);
  const pitch = state.phase ? look.pitch ?? 0 : 0;
  const {forward} = swimAxes(state.phase ? look.yaw : 0,pitch);
  const outward=state.phase==='hall' || state.phase==='pull';
  const nearExit=outward ? Math.max(0,Math.min(-forward.z,(gate.z+7-z)/4)) : 0;
  const fov=holeFov(72,aspect,nearExit);
  p.camera(eye,{x:eye.x-forward.x,y:y+forward.y,z:z+forward.z},aspect,0,fov+(84-fov)*tilt);
  p.draw(room);
  p.draw(threshold);
  if(state.phase==='sink') p.draw(swimShop,-gate.x,0,gate.z,0,0,gate.radius);
  if(state.phase==='hall') p.draw(swimBowl,-gate.x,0,gate.z,Math.PI,0,gate.radius);
  // A few specks give depth when the opening is out of sight.
  // Specks below the lip rush up past the swimmer even facing open water.
  if (pull) for(let i=0;i<64;i++) {
    const a = i*2.4, r = 1.3+i%7*.42;
    p.draw(mote,-gate.x+r*Math.cos(a),-2-i*.32,gate.z-2+r*Math.sin(a));
  }
  const t = still ? 0 : time;
  if (state.phase==='hall') drawRack(p,display,chamber,t);
  for(let i=0;i<120;i++) p.draw(mote,17*Math.sin(i*17),((i*3.73+t*.17)%18)-9,(i*7.13%46)-19);
}

// Only the dedicated square camera can supply the print. Keep the live
// lens, dissolves, overlays and saved ocean out of its render pass.
export function printScene({clear,lens},width) {
  return {clear,worldOnly:true,hudRuns:[],
    lens:{sx:lens.sx,sy:lens.sy,range:lens.range,time:lens.time,wide:1,lens:0,
      baseWidth:width,hudWidth:width,aa:1,over:1,worldScale:1,smooth:true,qualityLevel:0,
      mist:0,dof:0,flow:0,crossing:0,saveSea:false},
  };
}

// One square exposure, with opaque ink dots thinning out to bare cotton.
// The same PNG goes to the proof, phone and printer. No alpha gradient
// for a DTG white underbase to turn into a pale rectangular border.
export function deathPrint(source) {
  const canvas=document.createElement('canvas'), n=gibT.width;
  canvas.width=canvas.height=n;
  const ctx=canvas.getContext('2d',{willReadFrequently:true});
  const side=Math.min(source.width,source.height);
  ctx.drawImage(source,(source.width-side)/2,(source.height-side)/2,side,side,0,0,n,n);
  // Ordered screen on a 120 x 120 grid. Knock out whole squares, including
  // the last few islands of ink. The exposure itself stays at print detail.
  const dot=15, count=n/dot, edge=17;
  const bayer=[0,8,2,10,12,4,14,6,3,11,1,9,15,7,13,5];
  for(let y=0;y<count;y++) for(let x=0;x<count;x++) {
    const u=Math.min(x,count-1-x), v=Math.min(y,count-1-y);
    if(u>=edge && v>=edge) continue;
    const depth=Math.min(u,v)-.45*Math.max(0,edge-Math.max(u,v));
    if(depth-1 <= bayer[(y%4)*4+x%4]) ctx.clearRect(x*dot,y*dot,dot,dot);
  }
  return canvas;
}

// The HUD's night patch, frozen at frame zero. Only the permanent game
// address is printed. Keep the mark, the fuzz and the modules on one grid.
let badge;
function printLabel(ctx,right,bottom,step) {
  if(!badge) {
    const cells=qrcode('https://rax.ac/',{errorCorrectLevel:ErrorCorrectLevel.M}).modules;
    const qr=joinPatchQr(cells), mark=raxMarkTiny({suffix:'.ac'});
    const {plate,sides}=joinPatchNight;
    badge=document.createElement('canvas');
    badge.width=qr.width+2;
    const rows=mark.h+4, top=qr.size+2, inset=(qr.width-mark.w)/2;
    badge.height=top+rows+2;
    const c=badge.getContext('2d');
    const rect=(x,y,w,h,color)=>{
      c.fillStyle='#'+color.toString(16).padStart(6,'0');
      c.fillRect(x,y,w,h);
    };
    for(const [y,h] of [[0,qr.size],[top,rows]]) {
      rect(0,y+1,1,h,sides[0]);
      rect(qr.width+1,y+1,1,h,sides[1]);
      rect(1,y+h+1,qr.width,1,sides[2]);
      rect(1,y,qr.width,1,sides[3]);
    }
    drawQr((x,y,z,w,h,ink)=>rect(x,-y-h,w,h,ink),cells,1,-1,qr);
    rect(1,top+1,qr.width,rows,plate);
    const quiet=[[inset-1,1,inset+mark.w+1,rows-1]];
    for(const [x,y,w,ink] of labelFuzz(qr.width,rows,{plate,sides,quiet}))
      rect(1+x,top+1+y,w,1,ink);
    for(const dot of mark.pixels) rect(1+inset+dot.x,top+3+dot.y,1,1,parseInt(dot.color.slice(1),16));
  }
  const w=badge.width*step, h=badge.height*step;
  ctx.imageSmoothingEnabled=false;
  ctx.drawImage(badge,right-w,bottom-h,w,h);
}

export function shirtPrint(art) {
  const canvas=document.createElement('canvas');
  canvas.width=canvas.height=art.width;
  const context=canvas.getContext('2d');
  context.drawImage(art,0,0);
  printLabel(context,1650,1650,9);
  return canvas;
}

// Shared by the close-up and the physical display in the room.
export function gearPreview(art,item,width=gearWidth(item)) {
  const canvas=document.createElement('canvas');
  const w=gearWidth(item), h=Math.round(w/item.aspect);
  canvas.width=width; canvas.height=Math.round(width/item.aspect);
  const c=canvas.getContext('2d');
  c.scale(canvas.width/w,canvas.height/h);
  if(item.sku==='art') {
    // One source pixel becomes a 2 × 2 square on the 12-inch print.
    c.fillStyle=item.hex;
    c.fillRect(0,0,w,h);
    c.drawImage(art,0,0,w,h);
    printLabel(c,w-99,h-99,6);
    return canvas;
  }
  const ink=c.createLinearGradient(0,h,w,0);
  const palette=item.catalog===673 ? ['#ff9ac4','#9ce7ff','#fffaae','#77ffca','#ce98fe']:
    [item.hex,'#110f28',item.hex];
  palette.forEach((color,i)=>ink.addColorStop(i/(palette.length-1),color));
  c.fillStyle=ink; c.fillRect(0,0,w,h);
  const wide=item.aspect>1.8;
  if (wide) {
    c.fillStyle=item.catalog===853?'#64efaf':'#ad85ff';
    for(let j=0;j<17;j++) {
      const x=Math.round(w*(.06+.022*j)), y=Math.round(h*(.37+.11*Math.cos(j*.5)));
      c.fillRect(x,y,Math.round(.015*w),10+j*4);
      c.fillRect(x,Math.round(.72*h)-y,Math.round(.015*w),9);
    }
  }
  const side=Math.round(h*(wide?.94:.88));
  c.drawImage(art,wide?w-side-Math.round(h*.07):Math.round((w-side)/2),Math.round(h*.03),side,side);
  // Keep the code clear of stitched edges and the central impact. The mats
  // have space below the waveform, so the badge needn't cover the art.
  const inset=Math.round(h*(item.sku==='sleeve'?.115:.075));
  const step=Math.round(h/(wide?174:item.aspect===1?141:180));
  printLabel(c,wide?Math.round(w*.43):w-inset,h-inset,step);
  return canvas;
}

// Unlisted local textures. They must never join the stills in a death tape.
export function gibDisplay(textures) {
  let frame=null, revision=0;
  const areaOnShirt=placement(1,1);
  const keys=rack.map((item,i)=>{
    const name='gib-t-'+item.sku;
    let last=-1;
    const paint=(pixels,width,height)=>{
      if(last===revision) return false;
      last=revision;
      if(!frame) { pixels.fill(0); return; }
      const mini=document.createElement('canvas');
      mini.width=width;
      mini.height=height;
      const g=mini.getContext('2d');
      g.fillStyle=item.hex;
      g.fillRect(0,0,width,height);
      g.drawImage(frame.thumbnail(i),0,0,width,height);
      pixels.set(g.getImageData(0,0,width,height).data);
    };
    paint.aspect=item.aspect;
    textures.register(name,paint);
    return keyOf('fn:'+name+':256');
  });
  const meshes=rack.map((item,i)=>garment(keys[i],areaOnShirt,item));
  return {
    get frame() { return frame; },
    clear() {
      frame=null;
      revision++;
    },
    // Render before beginFrame reuses the scene. Never fall back to a
    // screenshot, which could expose HUD text or another player's view.
    capture(host, scene, seat, life, room, kind) {
      if (!host.canvas.width || !host.canvas.height) return;
      const width=gibT.width, height=width;
      let canvas, art;
      try {
        const source = host.renderPrint(printScene(scene,width),width,height);
        if (source?.width!==width || source.height!==height) return;
        art=deathPrint(source);
        canvas=shirtPrint(art);
      } catch (error) {
        console.warn('Gib T render unavailable',error?.name);
        return;
      }
      revision++;
      // The wall and menu share small previews. Only the open item needs
      // its full-size print, which is also the one approved at checkout.
      const thumbs=[];
      frame = { seat, life, room, kind, canvas, patch:areaOnShirt, hits:[], meshes,
        index:0, item:rack[0], sample:null,
        thumbnail(i) {
          return rack[i].color ? canvas : thumbs[i] ??= gearPreview(art,rack[i],256);
        },
        select(index) {
          this.index=index;
          this.item=rack[index];
          this.sample=this.item.color ? null : gearPreview(art,this.item);
        },
      };
      for(const key of keys) textures.resolve(key);
    },
  };
}

function garment(texture, patch, item) {
  return model(({quad,tri})=>{
    // Cloth faces the entrance. The side seams and sleeves turn away from it.
    const point = ([x,y,z=0]) => [(240-x)/60,(240-y)/60,z];
    const panel = (points,ink,wear) => quad(...points.map(point),ink,wear);
    if (!item.color) {
      const w=item.aspect>1.8?450:330, h=w/item.aspect;
      panel([[240-w/2,240-h/2],[240+w/2,240-h/2],[240+w/2,240+h/2],[240-w/2,240+h/2]],0xffffff,{texture});
      return;
    }
    const tint = gain => item.hex.slice(1).match(/../g).reduce((c,byte)=>c*256+Math.min(255,Math.round(parseInt(byte,16)*gain)),0);
    const cloth=tint(1), fold=tint(.74), rim=0x7bd5ce;
    panel([[100,96],[380,96],[385,443],[95,443]],[fold,cloth,fold,cloth]);
    for (const side of [-1,1]) {
      const half = (points,ink) => panel(points.map(([x,y,z])=>[240+side*x,y,z]),ink);
      half([[52,31],[142,61,.08],[140,96],[0,96]],[tint(1.2),fold,cloth,fold]);
      half([[142,61,.08],[231,178,.44],[152,223,.39],[140,197]],[tint(1.1),fold,cloth,fold]);
      half([[140,96],[142,61,.08],[140,197,-.02],[119,265,-.04]],[cloth,fold,cloth,fold]);
      half([[225,170,.39],[230,177,.41],[152,222,.36],[151,215,.34]],fold);
      half([[142,61,.08],[144,60,.08],[233,178,.44],[231,178,.44]],rim);
      half([[51,30],[53,32],[142,63,.08],[144,60,.08]],rim);
      half([[140,197],[142,197],[147,445],[145,443]],0x3a676e);
      half([[0,96],[0,70],[52,31],[90,96]],fold);
    }
    for (let i=0;i<24;i++) {
      const edge = (j,r) => [240+r*Math.cos(j*Math.PI/24),31+.68*r*Math.sin(j*Math.PI/24),-.04];
      tri(point([240,38]),point(edge(i,52)),point(edge(i+1,52)),0x050a10);
      panel([edge(i,52),edge(i+1,52),edge(i+1,58),edge(i,58)],0x42616b);
    }
    panel([[96,437,-.01],[384,437,-.01],[385,443,-.01],[95,443,-.01]],fold);
    const x=proof.left+patch.left/10, y=proof.top+patch.top/10;
    const r=x+patch.width/10, b=y+patch.height/10;
    panel([[x,y,-.05],[r,y,-.05],[r,b,-.05],[x,b,-.05]],0xffffff,{ texture });
  });
}

// The picker fits side by side or stacked. The code needs a square with
// space for its title, price and controls.
const pickerFit = (w,h) => Math.max(Math.min(w/224,h/148),Math.min(w/136,h/224));
const qrFit = (w,h) => Math.min(w/112,h/126);
function catalogLayout(w,h) {
  // Put the balance and Back under the grid. Pick the layout that gives the captions
  // the largest pixels while keeping every thumbnail on screen.
  let best;
  for(const columns of [4,3,2]) {
    const rows=Math.ceil((rack.length+1)/columns);
    const fit=Math.min(w/(columns*70+4),h/(rows*50+26));
    if(!best || fit>best.fit) best={columns,rows,fit};
  }
  return best;
}

// Keep the game grid unless a very coarse density leaves fewer dots than
// the smallest layout. In that case only the shop subdivides those pixels.
export function gibGrid(layout, open, qr, dpr = 1, catalog = false) {
  const {W,H,safeX,safeY,pixelScale} = layout;
  const w = Math.max(1,W-2*safeX), h = Math.max(1,H-2*safeY);
  const fit = !open ? Math.min(w/86,h/30) : catalog ? catalogLayout(w,h).fit : qr ? qrFit(w,h) : pickerFit(w,h);
  if (fit >= 1) return layout;
  // Choose the largest whole device pixel pitch that still fits.
  const pitch = Math.floor(pixelScale*dpr*fit);
  const scale = pitch ? pitch/dpr : pixelScale/Math.ceil(1/fit);
  const ratio = pixelScale/scale;
  return {W:Math.floor(W*ratio),H:Math.floor(H*ratio),safeX:Math.floor(safeX*ratio),
    safeY:Math.floor(safeY*ratio),pixelScale:scale};
}

// The same integer boxes place the HUD ink and the accessible controls.
// The shirt proof itself keeps the original, full-resolution local frame.
export function gibHud({W,H,safeX,safeY,pixelScale}, state, decorateRects) {
  const {tv, input, price, open, sizes, size, pending, message, cells, pay, localOnly, focusName, focusIndex} = state;
  const across = W-2*safeX, tall = H-2*safeY;
  const mint = 0xa8f4df, paper = 0xf4fff9, gold = 0xffdf90, sea = 0x092635, ink = 0x04141e;
  const targets = {};
  const center = (w,h) => ({x:Math.floor((W-w)/2), y:Math.floor((H-h)/2), w,h});
  // On a TV the controls need to read across the room. Keep one grid pixel
  // per dot in a small split pane before sacrificing the proof or a size.
  let u = tv ? 2 : input === 'touch' ? Math.max(1,Math.round(2/pixelScale)) : 1;
  let region,columns;
  const mesh = model(({rect:raw,small,text})=>{
    const rect = (x,y,z,w,h,c) => raw(-x-w,y,z,w,h,c);
    const fill = (x,y,w,h,c,z=.000006) => rect(x-W/2,H/2-y-h,z,w,h,c);
    const box = ({x,y,w,h},c,edge) => {
      fill(x,y,w,h,edge,.000005);
      fill(x+u,y+u,w-2*u,h-2*u,c,.000004);
    };
    const label = (word,x,y,c=paper,k=u) => small(word,x-W/2+smallWidth(word)*k/2,H/2-y-k,0,k,c);
    const line = (spans,b) => {
      const w = smallSpanWidth(spans,u);
      drawSpans({rect,small,text},spans,b.x-W/2+Math.floor((b.w-w)/2)+w/2,
        H/2-b.y-Math.floor((b.h-8*u)/2)-u,u,{tiny:true,shadow:null});
    };
    const panel = b => {
      fill(b.x,b.y+2*u,b.w,b.h,ink,.000009);
      fill(b.x,b.y,b.w,b.h,mint,.000008);
      fill(b.x+u,b.y+u,b.w-2*u,b.h-2*u,sea,.000007);
    };
    if (!open) {
      const key = input === 'pad' ? '[X] ' : input === 'touch' ? '' : '{F} ';
      const spans = hintSpans(key+(localOnly ? 'Gib pic' : 'Gib shop'),paper);
      const width=smallSpanWidth(spans,1)+24;
      u = Math.min(u,Math.max(1,Math.floor(across/width)),Math.max(1,Math.floor(tall/50)));
      const b = center(width*u,24*u);
      // Leave the return hole clear in landscape. In portrait it sits
      // higher on the screen, so the shop stays within thumb reach.
      const inset=Math.min(tall-b.h-2,Math.max(3*u,Math.round(tall*.05)));
      b.y = H-safeY-b.h-inset;
      if(!localOnly && across>tall && across>2*b.w+2*inset) b.x=W-safeX-b.w-inset;
      region = {id:'gib-offer',...b};
      panel(b);
      targets.offer=b;
      line(spans,b);
      return;
    }
    const back = input === 'pad' ? '[B] Back' : input === 'touch' ? 'Back' : '{esc} Back';
    if(state.catalog) {
      const grid=catalogLayout(across,tall);
      columns=grid.columns;
      u=Math.max(1,Math.floor(grid.fit));
      const cw=Math.min(116*u,Math.floor((across-4*u)/columns));
      const ch=Math.min(118*u,Math.floor((tall-26*u)/grid.rows));
      const b=center(columns*cw+4*u,grid.rows*ch+24*u);
      region={id:'gib-catalog',...b};
      panel(b);
      const slot=i=>({x:b.x+3*u+i%columns*cw,y:b.y+3*u+Math.floor(i/columns)*ch,w:cw-2*u,h:ch-2*u});
      targets.items=rack.map((item,i)=>{
        const area=slot(i), focused=focusIndex===i;
        box(area,ink,focused?gold:sea);
        const caption=(text,offset,color)=>label(text,area.x+Math.floor((area.w-smallWidth(text)*u)/2),
          area.y+area.h-offset*u,color);
        caption(item.name,21,paper);
        caption('$'+item.cents/100,11,focused?gold:mint);
        return area;
      });
      const pop=targets.pop=slot(rack.length);
      const focused=focusName==='gib-pop';
      box(pop,ink,focused?gold:sea);
      const dot=Math.max(1,Math.floor((pop.h-26*u)/18));
      const x=pop.x+Math.floor((pop.w-11*dot)/2), y=pop.y+Math.floor((pop.h-22*u-18*dot)/2);
      drawPop((dx,dy,w,h,c)=>fill(x+dx*dot,y+dy*dot,w*dot,h*dot,c,.000002));
      const caption=(word,offset,c)=>label(word,pop.x+Math.floor((pop.w-smallWidth(word)*u)/2),pop.y+pop.h-offset*u,c);
      caption(state.confirmPop?'Get Pop?':'Pop',21,paper);
      caption(state.pop?'Owned':POP_COST+' bops',11,focused?gold:mint);
      const footer=b.y+b.h-22*u;
      line(hintSpans((state.bops || 0)+' bops',mint),{x:b.x+3*u,y:footer,w:columns*cw-74*u,h:20*u});
      targets.close={x:b.x+b.w-73*u,y:footer,w:70*u,h:20*u};
      box(targets.close,sea,focusName==='close'?gold:sea);
      line(hintSpans(back,mint),targets.close);
      return;
    }
    if (state.enlarged) {
      u = Math.min(u,Math.max(1, Math.floor(tall/100)));
      const b = center(across,tall-2*u);
      region = {id:'gib-print',...b};
      panel(b);
      targets.proof = {x:b.x+u,y:b.y+u,w:b.w-2*u,h:b.h-24*u};
      targets.close = {x:b.x+u,y:b.y+b.h-23*u,w:b.w-2*u,h:22*u};
      const caption=state.item?.catalog ? state.item.name+'  '+state.item.size+'   '+back : 'Gib pic   '+back;
      const spans=hintSpans(caption,focusName==='close'?gold:mint);
      line(smallSpanWidth(spans,u)<targets.close.w ? spans : hintSpans(back,mint),targets.close);
      return;
    }
    if (cells) {
      // Whole modules with four clear modules on all sides. The QR replaces
      // the entire picker so a shared TV never needs to open a browser tab.
      const n = cells.length+8;
      u = Math.min(u,Math.max(1,Math.floor(qrFit(across,tall))));
      const pitch = Math.max(1, Math.floor(Math.min(across-12*u,tall-60*u)/n));
      const side = n*pitch;
      const b = center(Math.max(112*u,side+10*u),side+60*u);
      region = {id:'gib-qr',...b};
      panel(b);
      const q = targets.qr = {...center(side,side),y:b.y+21*u};
      // A cached bitmap sits over this target. No QR triangles per frame.
      const item=state.item || rack[0];
      const title = (orderable(item)?'Scan to buy  ':'Preview  ')+price;
      const font = smallWidth(title)*2*u <= b.w-4*u ? 2*u : u;
      label(title,Math.floor((W-smallWidth(title)*font)/2),b.y+Math.floor((20*u-8*font)/2),mint,font);
      const caption=item.name+(item.color?'  '+size:'');
      line(hintSpans(caption,gold),{x:b.x,y:q.y+side,w:b.w,h:14*u});
      const foot = {x:b.x+4*u,y:q.y+side+14*u,w:b.w-8*u,h:21*u};
      targets.close = {...foot,w:tv ? foot.w : Math.floor(foot.w/2)};
      line(hintSpans(back),targets.close);
      if (!tv) {
        targets.action = {...foot,x:foot.x+targets.close.w,w:foot.w-targets.close.w};
        line(hintSpans(state.payLabel || 'Open',mint),targets.action);
      }
      return;
    }
    // On a phone stack the proof above the controls. Reserve the size
    // grid only for shirts, keeping the footer stable on a failed request.
    u = Math.min(u,Math.max(1,Math.floor(pickerFit(across,tall))));
    const stacked = across < 270*u && tall >= 224*u;
    const compact = tall < (stacked ? 300 : 186)*u || across < (stacked ? 166 : 254)*u;
    const gear=state.item?.catalog;
    const fixed=gear && orderable(state.item);
    const controls = (fixed ? (compact ? 96 : 120) : (compact ? 144 : 182))*u;
    const info = Math.min((compact ? 136 : 164)*u,across-2*u);
    const aspect = gear ? state.item.aspect : 1;
    const side = stacked ? Math.min(Math.ceil(info/aspect),tall-controls-4*u) :
      Math.min((fixed?260:210)*u,Math.floor((tall-4*u)*aspect),across-info-2*u);
    const w = stacked ? info : info+side, h = stacked ? controls+side : Math.max(controls,Math.ceil(side/aspect));
    const b = center(w+2*u,h+2*u);
    region = {id:'gib-shop',...b};
    const x = b.x+u+(stacked ? 0 : side), y = b.y+u+(stacked ? side : Math.floor((h-controls)/2));
    targets.proof = {x:b.x+u,y:b.y+u,w:stacked ? info : side,h:stacked ? side : h};
    panel({x:x-u,y:y-u,w:info+2*u,h:controls+2*u});
    const gap = compact ? 6*u : 10*u;
    const left = x+gap, width = info-2*gap;
    const title=gear?state.item.name:'Gib T';
    const scale=Math.max(1,Math.min(compact?2:3,Math.floor((width-18*u)/(smallWidth(title)*u))));
    label(title,left,y+gap,mint,scale*u);
    targets.close = {x:x+info-22*u,y:y+2*u,w:20*u,h:20*u};
    const close = targets.close;
    for(let i=0;i<7;i++) for(const col of [i,6-i])
      fill(close.x+(col+7)*u,close.y+(i+6)*u,u,u,paper);
    const what = y+(compact ? 26 : 40)*u;
    label(gear?state.item.size:state.item?.name || 'True Royal',left,what,gold);
    if(!gear) label('Bella + Canvas 3001',left,what+10*u,0xb3dce2);
    const action = targets.action = {x:left,y:y+controls-(compact?34:40)*u,w:width,h:(compact?18:23)*u};
    if (fixed) {
      label(state.item.detail,left,what+12*u,0xb3dce2);
    } else if (gear) {
      label('Preview only',left,what+24*u,0xb3dce2);
      label('Proposed price',left,what+34*u,0xb3dce2);
    } else {
      const row = what+(compact?22:26)*u, gap=2*u;
      const bw = Math.floor((width-2*gap)/3);
      const bh = Math.floor((action.y-14*u-row-2*gap)/3);
      const boxes = targets.sizes = [];
      sizes.forEach((value,i)=>{
        const button = {x:left+(i%3)*(bw+gap),y:row+Math.floor(i/3)*(bh+gap),w:bw,h:bh};
        boxes.push(button);
        const chosen = value===size;
        box(button,chosen?mint:ink,focusIndex===i?gold:chosen?mint:0x497b8e);
        line(hintSpans(value,chosen?ink:paper),button);
      });
    }
    if (!gear || fixed)
      line(hintSpans('US shipping incl. + tax',0xb3dce2),{x:left,y:action.y-14*u,w:width,h:14*u});
    const enabled = !pending && !!(gear || size);
    fill(action.x,action.y,width,action.h,enabled ? gold : 0x235064);
    const caption = pay ? 'Open Stripe' : state.actionLabel || 'Pick size';
    const pad = input === 'pad' && enabled;
    line(hintSpans((pad ? '[A] ' : '')+caption+'   '+price,enabled ? ink : paper),action);
    const guide = message || (input === 'pad' ? '[X] Zoom   [B] Back' : input === 'keys' ? '{Z} Zoom   {esc} Back' : 'Tap to zoom');
    line(hintSpans(guide,message ? gold : mint),{x:left,y:action.y+action.h,w:width,h:14*u});
    // Gamepad navigation does not always trigger CSS :focus-visible.
    if (focusName === 'close' || focusName === 'proof' || focusName === 'buy' || focusName === 'pay') {
      const r = focusName==='close' ? targets.close : focusName==='proof' ? targets.proof : action;
      const c = r===action ? paper : gold;
      fill(r.x,r.y,r.w,u,c,0);
      fill(r.x,r.y+r.h-u,r.w,u,c,0);
      fill(r.x,r.y,u,r.h,c,0);
      fill(r.x+r.w-u,r.y,u,r.h,c,0);
    }
  }, decorateRects);
  return {mesh,targets,region,unit:u,columns};
}
