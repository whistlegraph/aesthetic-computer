import { placement, proof, rack, gibT, orderable, gearWidth } from './gib-t-product.mjs';
import { keyOf } from './textures.mjs';
import { model, smallWidth } from './paint.mjs';
import { drawSpans, hintSpans, smallSpanWidth } from './highlight.mjs';
import { raxMark } from './rax-mark.mjs';
import { qrcode, ErrorCorrectLevel } from './qr.mjs';
import { gate, chamber, shaft, swimAxes, pullSeconds } from './midlife.mjs';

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

function drawFall(p,s,aspect,time,look,display) {
  const t=Math.min(1,Math.max(0,(s.y+5)/6));
  const pitch=Math.max(-89,(look.pitch||0)-54*t*t*(3-2*t));
  const {forward:f}=swimAxes(look.yaw,pitch);
  const eye={x:-s.x,y:s.y,z:s.z};
  p.camera(eye,{x:eye.x-f.x,y:s.y+f.y,z:s.z+f.z},aspect,0,78);
  p.draw(ceiling);
  p.draw(walls);
  p.draw(floor);
  if(display) p.draw(display.mesh,0,-3.77+.12*Math.sin(time),shaft.end-1,.065*Math.sin(.76*time),0,.83);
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
  p.camera(eye,{x:eye.x-forward.x,y:y+forward.y,z:z+forward.z},aspect,0,72+12*tilt);
  p.draw(room);
  p.draw(threshold);
  // A few specks give depth when the opening is out of sight.
  // Specks below the lip rush up past the swimmer even facing open water.
  if (pull) for(let i=0;i<64;i++) {
    const a = i*2.4, r = 1.3+i%7*.42;
    p.draw(mote,-gate.x+r*Math.cos(a),-2-i*.32,gate.z-2+r*Math.sin(a));
  }
  const t = still ? 0 : time;
  if (display && state.phase === 'hall') {
    const drift = still ? 0 : Math.sin(t*.9);
    p.draw(display.mesh,0,.14*drift,chamber.end-.8,.065*drift,0,1,.02*drift);
  }
  for(let i=0;i<120;i++) p.draw(mote,17*Math.sin(i*17),((i*3.73+t*.17)%18)-9,(i*7.13%46)-19);
}

// Reuse only the world and projection from the last ocean frame. Print
// every part at the full raster size, independent of the live quality tier.
export function printScene(frame,width,waterTime=0) {
  const {sx,sy}=frame.worldWaves||{};
  // The nose and chin are a first-person camera aid made of world
  // triangles. Exclude them only on the print, keeping the live pass intact.
  let {hudRuns}=frame;
  if (frame.cameraFace) {
    hudRuns=Array.from(hudRuns||[]);
    const i=hudRuns.findIndex((start,index)=>index%2===0 && start>frame.cameraFace[0]);
    hudRuns.splice(i<0?hudRuns.length:i,0,...frame.cameraFace);
  }
  return { ...frame, hudRuns, worldOnly:true, strokes:null, overlay:null, flight:0,
    worldWaves:null, stillWater:waterTime && !frame.lens ? {sx,sy,time:waterTime} : null,
    lens:frame.lens && { ...frame.lens, baseWidth:width, hudWidth:width,
      aa:1, over:1, worldScale:1, fovea:0, smooth:true, qualityLevel:0,
      saveSea:false, crossing:0, spray:null, pulse:null, lost:null, ring:null, flight:0,
      flow:frame.lens.flow||waterTime,
      blur:null, dof:0, bokeh:0, scan:0, idle:0, chroma:0, grain:0, dither:0,
      squint:0, readingDisplay:false, paperCorner:null,
    },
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
  const image=ctx.getImageData(0,0,n,n);
  const edge=230, dot=20;
  for(let y=0;y<n;y++) {
    const v=Math.min(y,n-1-y);
    for(let x=0;x<n;x++) {
      const u=Math.min(x,n-1-x);
      if (u>=edge && v>=edge) { x=n-edge-1; continue; }
      const d=Math.min(u,v)-Math.max(0,edge-Math.max(u,v))*.32;
      const radius=Math.min(14.2,Math.max(0,(d-12)*.066));
      const dx=(x+((y/dot|0)%2)*10)%dot-9.5, dy=y%dot-9.5;
      if (dx*dx+dy*dy>radius*radius) image.data[(y*n+x)*4+3]=0;
    }
  }
  ctx.putImageData(image,0,0);
  return canvas;
}

// Only the permanent game address belongs in the ink. Keep a full four-module
// quiet zone, opaque white under the code and whole pixels throughout.
let joinCode, mark;
function printLabel(ctx,x,y,step) {
  joinCode ??= qrcode('https://rax.ac/',{errorCorrectLevel:ErrorCorrectLevel.M}).modules;
  mark ??= raxMark({suffix:'.ac'});
  const side=(joinCode.length+8)*step;
  const logoWidth=(mark.w+4)*step;
  const height=(mark.h+4)*step;
  ctx.fillStyle='#160f2d';
  ctx.fillRect(x-logoWidth,y+side-height,logoWidth,height);
  for(const dot of mark.pixels) {
    ctx.fillStyle=dot.color;
    ctx.fillRect(x-logoWidth+(2+dot.x)*step,y+side-height+(2+dot.y)*step,step,step);
  }
  ctx.fillStyle='#fff';
  ctx.fillRect(x,y,side,side);
  ctx.fillStyle='#000';
  joinCode.forEach((row,j)=>row.forEach((dark,i)=>{
    if(dark) ctx.fillRect(x+(4+i)*step,y+(4+j)*step,step,step);
  }));
}

export function shirtPrint(art) {
  const canvas=document.createElement('canvas');
  canvas.width=canvas.height=art.width;
  const context=canvas.getContext('2d');
  context.drawImage(art,0,0);
  printLabel(context,1360,1380,9);
  return canvas;
}

// Shared by the close-up and the physical display in the room.
export function gearPreview(art,item) {
  const canvas=document.createElement('canvas');
  canvas.width=gearWidth(item); canvas.height=Math.round(canvas.width/item.aspect);
  const c=canvas.getContext('2d'), w=canvas.width, h=canvas.height;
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
  const side=Math.round(h*(wide?.94:.79));
  c.drawImage(art,wide?w-side-46:Math.round((w-side)/2),wide?Math.round((h-side)/2):0,side,side);
  const step=Math.floor(h/(wide?98:113));
  printLabel(c,Math.round(w*(wide?.28:.5)+9*step),Math.round(h*(wide?.58:.66)),step);
  return canvas;
}

// An unlisted, local texture. It must never join the stills in a death tape.
export function gibDisplay(textures) {
  const texture = keyOf('fn:gib-t:256');
  let frame = null, changed = false;
  textures.register('gib-t', (pixels,width,height) => {
    if (!changed) return false;
    changed = false;
    if (!frame) { pixels.fill(0); return; }
    const mini = document.createElement('canvas');
    mini.width = width;
    mini.height = height;
    const g = mini.getContext('2d');
    g.fillStyle=frame.item.hex;
    g.fillRect(0,0,width,height);
    g.drawImage(frame.sample || frame.canvas,0,0,width,height);
    pixels.set(g.getImageData(0,0,width,height).data);
  });
  return {
    get frame() { return frame; },
    clear() {
      if (!frame) return;
      frame = null;
      changed = true;
    },
    // Render before beginFrame reuses the scene. Never fall back to a
    // screenshot, which could expose HUD text or another player's view.
    capture(host, scene, seat, life, room, {kind='water',area,waterTime}={}) {
      if (!host.canvas.width || !host.canvas.height) return;
      const patch = area ?? placement(host.canvas.width,host.canvas.height);
      const {width,height} = patch;
      let canvas, art;
      try {
        const source = host.renderPrint(printScene(scene,width,waterTime),width,height);
        if (source?.width!==width || source.height!==height) return;
        art=deathPrint(source);
        canvas=shirtPrint(art);
      } catch (error) {
        console.warn('Gib T render unavailable',error?.name);
        return;
      }
      frame = { seat, life, room, kind, canvas, patch:placement(1,1),
        select(index) {
          this.index=(index+rack.length)%rack.length;
          this.item=rack[this.index];
          this.sample=this.item.color ? null : gearPreview(art,this.item);
          this.mesh=garment(texture,this.patch,this.item);
          changed=true;
          textures.resolve(texture);
        },
      };
      frame.select(0);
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

// Keep the game grid unless a very coarse density leaves fewer dots than
// the smallest layout. In that case only the shop subdivides those pixels.
export function gibGrid(layout, open, qr, dpr = 1) {
  const {W,H,safeX,safeY,pixelScale} = layout;
  const w = Math.max(1,W-2*safeX), h = Math.max(1,H-2*safeY);
  const fit = !open ? Math.min(w/146,h/49) : qr ? qrFit(w,h) : pickerFit(w,h);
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
  let region;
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
      const item=state.item || rack[0];
      const spans = hintSpans(key+(localOnly ? 'Gib pic' : item.color ? 'Gib T  '+price : orderable(item) ? 'Buy  '+price : 'Preview '+price),paper);
      const width=localOnly ? smallSpanWidth(spans,1)+16 : 142;
      u = Math.min(u,Math.max(1,Math.floor(across/width)),Math.max(1,Math.floor(tall/80)));
      const b = center(width*u,(localOnly?22:40)*u);
      b.y = H-safeY-b.h-Math.min(tall-b.h-2,Math.max(3*u,Math.round(tall*.05)));
      region = {id:'gib-offer',...b};
      panel(b);
      if (localOnly) { targets.offer=b; line(spans,b); return; }
      const side=25*u;
      targets.previous={x:b.x,y:b.y,w:side,h:b.h};
      targets.next={x:b.x+b.w-side,y:b.y,w:side,h:b.h};
      for (const [area,dir] of [[targets.previous,-1],[targets.next,1]]) {
        const x=area.x+Math.floor(area.w/2), y=area.y+Math.floor(area.h/2);
        for(let j=-5;j<=5;j++) fill(x+dir*(2-Math.abs(j))*u-u,y+j*u,3*u,u,mint,0);
      }
      const middle={x:b.x+side,y:b.y,w:b.w-2*side,h:18*u};
      line(hintSpans(item.name,mint),middle);
      targets.offer={...middle,h:b.h};
      fill(middle.x,middle.y+middle.h,middle.w,19*u,ink);
      line(spans,{...middle,y:middle.y+middle.h,h:22*u});
      return;
    }
    const back = input === 'pad' ? '[B] Back' : input === 'touch' ? 'Back' : '{esc} Back';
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
      const caption=(item.color?'Gib T  ':'')+item.name;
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
    // The controls take the same space when a request fails. On a phone,
    // stack the shirt above them. In a short pane shrink the shirt first.
    u = Math.min(u,Math.max(1,Math.floor(pickerFit(across,tall))));
    const stacked = across < 270*u && tall >= 224*u;
    const compact = tall < (stacked ? 300 : 186)*u || across < (stacked ? 166 : 254)*u;
    const controls = (compact ? 144 : 182)*u;
    const info = Math.min((compact ? 136 : 164)*u,across-2*u);
    const side = stacked ? Math.min(info,tall-controls-4*u) :
      Math.min(210*u,tall-4*u,across-info-2*u);
    const w = stacked ? info : info+side, h = stacked ? controls+side : Math.max(controls,side);
    const b = center(w+2*u,h+2*u);
    region = {id:'gib-shop',...b};
    panel(b);
    const x = b.x+u+(stacked ? 0 : side), y = b.y+u+(stacked ? side : Math.floor((h-controls)/2));
    targets.proof = {x:b.x+u,y:b.y+u,w:stacked ? info : side,h:stacked ? side : h};
    const gap = compact ? 6*u : 10*u;
    const left = x+gap, width = info-2*gap;
    const gear=state.item?.catalog;
    const title=gear?state.item.name:'Gib T';
    const scale=Math.max(1,Math.min(compact?2:3,Math.floor((width-18*u)/(smallWidth(title)*u))));
    label(title,left,y+gap,mint,scale*u);
    targets.close = {x:x+info-22*u,y:b.y+(stacked ? side : 0)+3*u,w:20*u,h:20*u};
    const close = targets.close;
    for(let i=0;i<7;i++) for(const col of [i,6-i])
      fill(close.x+(col+7)*u,close.y+(i+6)*u,u,u,paper);
    const what = y+(compact ? 26 : 40)*u;
    label(gear?state.item.size:state.item?.name || 'True Royal',left,what,gold);
    if(!gear) label('Bella + Canvas 3001',left,what+10*u,0xb3dce2);
    const action = targets.action = {x:left,y:y+controls-(compact?34:40)*u,w:width,h:(compact?18:23)*u};
    if (tv || gear) {
      const sale=orderable(state.item || rack[0]);
      label(sale?'Printed by Printful':'Preview only',left,what+24*u,0xb3dce2);
      label(sale?'US shipping included':'Proposed price',left,what+34*u,0xb3dce2);
      if(sale) label('Tax extra',left,what+44*u,0xb3dce2);
      line(hintSpans(!sale?'View on phone':gear?'Checkout on phone':'Pick size on phone',mint), {x:left,y:action.y-21*u,w:width,h:17*u});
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
      line(hintSpans('US shipping incl. + tax',0xb3dce2),{x:left,y:action.y-14*u,w:width,h:14*u});
    }
    const enabled = !pending;
    fill(action.x,action.y,width,action.h,enabled ? gold : 0x235064);
    const caption = pending ? 'Preparing...' : pay ? 'Open Stripe' : gear && !orderable(state.item) ? 'Scan preview' : !tv && size ? 'Checkout' : 'Scan to buy';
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
  return {mesh,targets,region,unit:u};
}
