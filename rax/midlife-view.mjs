import { rack, gibT } from './gib-t-product.mjs';
import { keyOf } from './textures.mjs';
import { gibHandle } from './gib-handle.mjs';
import { gearPreview, shirtPrint } from './gib-gear.mjs';
import { mockup } from './gib-models.mjs';
import { teePrint } from './gib-tee.mjs';
import { samples, exhibits, handleColors } from './gib-showroom.mjs';
export { drawMidlife } from './gib-showroom.mjs';

// Only the dedicated square camera can supply the print. Keep the live
// lens, dissolves, overlays and saved ocean out of its render pass.
export function printScene({clear,lens,metal},width) {
  return {clear,worldOnly:true,hudRuns:[],metal,
    lens:{sx:lens.sx,sy:lens.sy,range:lens.range,time:lens.time,wide:1,lens:0,lit:!!metal,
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

// Unlisted local textures. They must never join the stills in a death tape.
export function gibDisplay(textures,portrait) {
  let frame=null, revision=0;
  // The five heads never change in a visit. Take each picture once.
  const pictures=new Map();
  const picture=item=>{
    if(!pictures.has(item)) pictures.set(item,portrait?.(item));
    return pictures.get(item);
  };
  const keys=rack.map((item,i)=>{
    const name='gib-t-'+item.sku;
    let last=-1;
    const paint=(pixels,width,height)=>{
      if(last===revision) return false;
      last=revision;
      if(!frame?.printable) { pixels.fill(0); return; }
      const mini=document.createElement('canvas');
      mini.width=width;
      mini.height=height;
      const g=mini.getContext('2d');
      g.fillStyle=item.color?frame.shirt.hex:item.hex;
      g.fillRect(0,0,width,height);
      g.drawImage(frame.thumbnail(i),0,0,width,height);
      pixels.set(g.getImageData(0,0,width,height).data);
    };
    paint.aspect=item.aspect;
    textures.register(name,paint);
    return keyOf('fn:'+name+':256');
  });

  const sign=exhibits.findIndex(e=>e.item===handleColors);
  let blanks;
  function display(art,seat,life,room,kind) {
    let canvas, thumbs=[], lastName, lastColors;
    return {
      seat, life, room, kind, printable:!!art, hits:[], meshes:samples(art?keys:[],null,picture),
      shirt:rack[0], handle:null,
      // Presence can arrive after the camera has fired. Recompose from the
      // original, never from a previously signed print.
      identify(member) {
        if(member?.handle===lastName && member?.colors===lastColors) return;
        lastName=member?.handle;
        lastColors=member?.colors;
        const next=gibHandle(member);
        if(next?.text===this.handle?.text && (!next || next.inks.every((c,i)=>c===this.handle.inks[i]))) return;
        this.handle=next;
        this.meshes[sign]=mockup(handleColors,null,next);
        canvas=null;
        thumbs=[];
        revision++;
      },
      get canvas() { return canvas??=shirtPrint(art,this.handle); },
      thumbnail(i) {
        const item=rack[i];
        return item.color ? this.canvas : thumbs[i]??=gearPreview(art,item,Math.round(256*Math.min(1,item.aspect)),this.handle);
      },
      chooseShirt(shirt) {
        if(shirt===this.shirt) return;
        this.shirt=shirt;
        this.meshes[0]=mockup(shirt,art?keys[0]:null);
        revision++;
      },
      proof(item) {
        if(item.tee) return teePrint(item,picture(item));
        return item.color ? this.canvas : gearPreview(art,item,undefined,this.handle);
      },
    };
  }
  return {
    get frame() { return frame; },
    film({seat,life,room,event},reel) {
      if(!reel) return;
      // A failed print readback needn't take the in-world camera with it.
      frame ??= display(null,seat,life,room,event.water?'water':'air');
      frame.reel=reel;
    },
    // Only the original local seat can carry its captured image. No
    // pixels or print reference ever travel over the room connection.
    enter(print,seat,room) {
      frame = print;
      frame.seat = seat;
      frame.room = room;
      revision++;
    },
    // Only the shirt needs a picture. Other samples work without a shot.
    hall(seat,life,room,kind,member) {
      if(!frame && (!blanks || blanks.seat!==seat || blanks.life!==life || blanks.room!==room || blanks.kind!==kind))
        blanks=display(null,seat,life,room,kind);
      const current=frame || blanks;
      current.identify(member);
      return current;
    },
    clear() {
      frame=blanks=null;
      revision++;
    },
    // Render before beginFrame reuses the scene. Never fall back to a
    // screenshot, which could expose HUD text or another player's view.
    capture(host, scene, seat, life, room, kind) {
      if (!host.canvas.width || !host.canvas.height) return;
      const width=gibT.width, height=width;
      try {
        const source = host.renderPrint(printScene(scene,width),width,height);
        if (source?.width!==width || source.height!==height) return;
        frame=display(deathPrint(source),seat,life,room,kind);
      } catch (error) {
        console.warn('Gib T render unavailable',error?.name);
        return;
      }
      revision++;
      for(const key of keys) textures.resolve(key);
    },
  };
}
