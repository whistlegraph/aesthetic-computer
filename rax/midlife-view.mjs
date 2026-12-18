import { placement, rack, gibT, orderable, shirtColors, shopName } from './gib-t-product.mjs';
import { drawPop, POP_COST } from './pop.mjs';
import { keyOf } from './textures.mjs';
import { model, smallWidth } from './paint.mjs';
import { drawSpans, hintSpans, smallSpanWidth } from './highlight.mjs';
import { gearPreview, shirtPrint } from './gib-gear.mjs';
export { gearPreview, shirtPrint } from './gib-gear.mjs';
import { mockup } from './gib-models.mjs';
import { samples } from './gib-showroom.mjs';
export { drawMidlife } from './gib-showroom.mjs';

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
      g.fillStyle=item.color?frame.shirt.hex:item.hex;
      g.fillRect(0,0,width,height);
      g.drawImage(frame.thumbnail(i),0,0,width,height);
      pixels.set(g.getImageData(0,0,width,height).data);
    };
    paint.aspect=item.aspect;
    textures.register(name,paint);
    return keyOf('fn:'+name+':256');
  });
  let meshes;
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
      // The tables and menu share small previews. Only the open item needs
      // its full-size print, which is also the one approved at checkout.
      const thumbs=[];
      frame = { seat, life, room, kind, canvas, patch:areaOnShirt, hits:[], meshes:(meshes??=samples(keys)).slice(),
        index:0, item:rack[0], shirt:rack[0], sample:null,
        thumbnail(i) {
          const item=rack[i];
          return item.color ? canvas : thumbs[i] ??= gearPreview(art,item,Math.round(256*Math.min(1,item.aspect)));
        },
        select(index,shirt=this.shirt) {
          this.index=index;
          if (rack[index].color && shirt!==this.shirt) {
            this.shirt=shirt;
            this.meshes[index]=mockup(shirt,keys[index]);
            revision++;
          }
          this.item=rack[index].color ? shirt : rack[index];
          this.sample=this.item.color ? null : gearPreview(art,this.item);
        },
      };
      for(const key of keys) textures.resolve(key);
    },
  };
}

// The picker fits side by side or stacked. The code needs a square with
// space for its title, price and controls.
const pickerFit = (w,h) => Math.max(Math.min(w/224,h/160),Math.min(w/138,h/236));
const qrFit = (w,h) => Math.min(w/112,h/126);
function catalogLayout(w,h) {
  // One row on a wide display, one column on a phone. Keep the bank and
  // the bops-only item in a separate footer.
  const columns=w>=h?rack.length:1, rows=rack.length/columns;
  const fit=Math.min(w/(Math.max(136,columns*86)+4),h/(rows*(columns===1?66:86)+32));
  return {columns,rows,fit};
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
      const cw=Math.min((columns===1?212:148)*u,Math.floor((across-4*u)/columns));
      const ch=Math.min(146*u,Math.floor((tall-32*u)/grid.rows));
      const b=center(columns*cw+4*u,grid.rows*ch+30*u);
      region={id:'gib-catalog',...b};
      panel(b);
      const slot=i=>({x:b.x+3*u+i%columns*cw,y:b.y+3*u+Math.floor(i/columns)*ch,w:cw-2*u,h:ch-2*u});
      targets.items=rack.map((item,i)=>{
        const area=slot(i), focused=focusIndex===i;
        box(area,ink,focused?gold:sea);
        const caption=(text,offset,color)=>label(text,area.x+Math.floor((area.w-smallWidth(text)*u)/2),
          area.y+area.h-offset*u,color);
        caption(shopName(item),21,paper);
        caption('$'+item.cents/100,11,focused?gold:mint);
        return area;
      });
      const footer=b.y+b.h-26*u;
      const popWidth=Math.min(82*u,b.w-84*u);
      const pop=targets.pop={x:b.x+Math.floor((b.w-popWidth)/2),y:footer,w:popWidth,h:24*u};
      const focused=focusName==='gib-pop';
      box(pop,ink,focused?gold:sea);
      drawPop((dx,dy,w,h,c)=>fill(pop.x+(4+dx)*u,pop.y+(3+dy)*u,w*u,h*u,c,.000002));
      const caption=state.pop?'Owned':state.confirmPop?'Get Pop?':'Pop '+POP_COST+' bops';
      line(hintSpans(caption,focused?gold:mint),{...pop,x:pop.x+15*u,w:pop.w-16*u});
      const wing=Math.floor((b.w-pop.w)/2)-3*u;
      line(hintSpans((state.bops || 0)+' bops',mint),{x:b.x+3*u,y:footer,w:wing,h:pop.h});
      targets.close={x:b.x+b.w-wing-3*u,y:footer,w:wing,h:pop.h};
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
    const stacked = across < 270*u && tall >= 236*u;
    const compact = tall < (stacked ? 300 : 186)*u || across < (stacked ? 166 : 254)*u;
    const gear=state.item?.catalog;
    const fixed=gear && orderable(state.item);
    const controls = (fixed ? (compact ? 96 : 120) : (compact ? 156 : 194))*u;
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
    const action = targets.action = {x:left,y:y+controls-(compact?34:40)*u,w:width,h:(compact?18:23)*u};
    if (fixed) {
      label(state.item.detail,left,what+12*u,0xb3dce2);
    } else if (gear) {
      label('Preview only',left,what+24*u,0xb3dce2);
      label('Proposed price',left,what+34*u,0xb3dce2);
    } else {
      const gap=2*u;
      const sw=Math.floor((width-gap*(shirtColors.length-1))/shirtColors.length);
      const sh=(compact?18:22)*u;
      targets.colors=shirtColors.map((shirt,i)=>{
        const swatch={x:left+i*(sw+gap),y:what+12*u,w:sw,h:sh};
        const picked=shirt===(state.item || rack[0]);
        const active=state.colorFocus===i;
        box(swatch,parseInt(shirt.hex.slice(1),16),active?gold:picked?mint:0x497b8e);
        if(picked) {
          const c=shirt.sku==='ash'?ink:paper;
          const cx=swatch.x+Math.floor(sw/2), cy=swatch.y+Math.floor(sh/2);
          for(let j=0;j<8;j++) fill(cx+(j-4)*u,cy+(j<3?j-1:5-j)*u,u,2*u,c,.000002);
        }
        return swatch;
      });
      const row=what+16*u+sh;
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
