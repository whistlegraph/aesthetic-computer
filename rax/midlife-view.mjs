import { placement, proof } from './gib-t-product.mjs';
import { keyOf } from './textures.mjs';
import { model, smallWidth } from './paint.mjs';
import { drawSpans, hintSpans, smallSpanWidth } from './highlight.mjs';
import { drawQr } from './hud.mjs';
import { gate, chamber, swimAxes, pullSeconds } from './midlife.mjs';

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

export function drawMidlife(p, state, aspect, time, still, look = state, display = null) {
  const {x,y,z} = state;
  const eye = {x:-x,y,z};
  const pull = still ? 0 : (state.pull || 0)/pullSeconds;
  const tilt = pull*pull*(3-2*pull);
  const pitch = state.phase ? look.pitch ?? 0 : 0;
  const {forward} = swimAxes(state.phase ? look.yaw : 0,pitch-(pitch+66)*tilt);
  p.look();
  p.planet=0;
  p.shiftX=p.shiftY=0;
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
    g.drawImage(frame.canvas,0,0,width,height);
    pixels.set(g.getImageData(0,0,width,height).data);
  });
  return {
    get frame() { return frame; },
    clear() {
      if (!frame) return;
      frame = null;
      changed = true;
    },
    // Called in the same task as present(), before the GPU discards the buffer.
    capture(surface, seat, life, room) {
      let source;
      try { source = surface(); } catch { return; }
      if (!source.width || !source.height) return;
      const canvas = document.createElement('canvas');
      const k = Math.min(1,2048/Math.max(source.width,source.height));
      canvas.width = Math.round(source.width*k);
      canvas.height = Math.round(source.height*k);
      const g = canvas.getContext('2d',{alpha:false});
      try {
        g.drawImage(source,0,0,canvas.width,canvas.height);
        g.getImageData(0,0,1,1); // Skip a tainted surface without breaking play.
      } catch { return; }
      const patch = placement(canvas.width,canvas.height);
      frame = { seat, life, room, canvas, patch, mesh:garment(texture,patch) };
      changed = true;
      textures.resolve(texture);
    },
  };
}

function garment(texture, patch) {
  return model(({quad,tri})=>{
    // Cloth faces the entrance. The side seams and sleeves turn away from it.
    const point = ([x,y,z=0]) => [(240-x)/60,(240-y)/60,z];
    const panel = (points,ink,wear) => quad(...points.map(point),ink,wear);
    const black = 0x080c13, fold = 0x1a2632, rim = 0x7bd5ce;
    panel([[100,96],[380,96],[385,443],[95,443]],[fold,black,fold,black]);
    for (const side of [-1,1]) {
      const half = (points,ink) => panel(points.map(([x,y,z])=>[240+side*x,y,z]),ink);
      half([[52,31],[142,61,.08],[140,96],[0,96]],[0x31434b,fold,black,fold]);
      half([[142,61,.08],[231,178,.44],[152,223,.39],[140,197]],[0x334453,fold,black,fold]);
      half([[140,96],[142,61,.08],[140,197,-.02],[119,265,-.04]],[black,fold,black,0x212f39]);
      half([[225,170,.39],[230,177,.41],[152,222,.36],[151,215,.34]],0x405963);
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
    panel([[96,437,-.01],[384,437,-.01],[385,443,-.01],[95,443,-.01]],0x273642);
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
  const fit = !open ? Math.min(w/86,h/32) : qr ? qrFit(w,h) : pickerFit(w,h);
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
  const {tv, input, price, open, sizes, size, pending, message, cells, pay} = state;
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
      const spans = hintSpans(key+'Buy Gib T',paper);
      const pw = smallWidth(price)+10, width = smallSpanWidth(spans,1)+pw+16;
      u = Math.min(u,Math.max(1,Math.floor(across/width)),Math.max(1,Math.floor(tall/80)));
      const b = center(width*u,22*u);
      b.y = H-safeY-b.h-Math.max(3*u,Math.round(tall*.05));
      region = {id:'gib-offer',...b};
      targets.offer = b;
      panel(b);
      const tag = {x:b.x+b.w-(pw+3)*u, y:b.y+3*u, w:pw*u, h:b.h-6*u};
      fill(tag.x,tag.y,tag.w,tag.h,gold);
      label(price,tag.x+5*u,tag.y+4*u,ink);
      line(spans,{...b,w:b.w-(pw+3)*u});
      return;
    }
    const back = input === 'pad' ? '[B] Back' : input === 'touch' ? 'Back' : '{esc} Back';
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
      drawQr(rect,cells,q.x-W/2,H/2-q.y,{module:pitch,size:side,margin:4});
      const title = 'Scan to pay';
      label(title,Math.floor((W-smallWidth(title)*2*u)/2),b.y+3*u,mint,2*u);
      line(hintSpans('Gib T   '+size+'   '+price,gold),{x:b.x,y:q.y+side,w:b.w,h:14*u});
      const foot = {x:b.x+4*u,y:q.y+side+14*u,w:b.w-8*u,h:21*u};
      targets.close = {...foot,w:tv ? foot.w : Math.floor(foot.w/2)};
      line(hintSpans(back),targets.close);
      if (!tv) {
        targets.action = {...foot,x:foot.x+targets.close.w,w:foot.w-targets.close.w};
        line(hintSpans('Open Stripe',mint),targets.action);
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
    label('Gib T',left,y+gap,mint,(compact ? 2 : 3)*u);
    targets.close = {x:x+info-22*u,y:b.y+(stacked ? side : 0)+3*u,w:20*u,h:20*u};
    const close = targets.close;
    for(let i=0;i<7;i++) for(const col of [i,6-i])
      fill(close.x+(col+7)*u,close.y+(i+6)*u,u,u,paper);
    const what = y+(compact ? 26 : 40)*u;
    label('Your death frame',left,what);
    label('Black Bella + Canvas 3001',left,what+10*u,0xb3dce2);
    const row = what+(compact ? 23 : 26)*u, bh = (compact ? 16 : 21)*u;
    const bw = Math.floor((width-8*u)/5);
    const boxes = targets.sizes = [];
    sizes.forEach((value,i)=>{
      const n = i<5 ? 5 : sizes.length-5;
      const delta = Math.floor((width-(bw+2*u)*n+2*u)/2);
      const button = {x:left+delta+(i%5)*(bw+2*u),y:row+Math.floor(i/5)*(bh+2*u),w:bw,h:bh};
      boxes.push(button);
      const chosen = value === size, focus = input === 'pad' && value === (size || 'M');
      box(button,chosen ? mint : ink,focus ? gold : chosen ? mint : 0x497b8e);
      line(hintSpans(value,chosen ? ink : paper),button);
    });
    const terms = row+bh*2+(compact ? 6 : 8)*u;
    label('Printed by Printful',left,terms,0xb3dce2);
    label('US shipping included, tax extra',left,terms+10*u,0xb3dce2);
    const action = targets.action = {x:left,y:terms+(compact ? 22 : 26)*u,w:width,h:(compact ? 18 : 22)*u};
    const enabled = !pending && (size || pay);
    fill(action.x,action.y,width,action.h,enabled ? gold : 0x235064);
    const caption = pending ? 'Preparing...' : pay ? 'Open Stripe' : size ? 'Checkout' : 'Choose size';
    const pad = input === 'pad' && !pay && !pending;
    const button = pad && !size ? 'Select M' : caption;
    line(hintSpans((pad ? '[A] ' : '')+button+'   '+price,enabled ? ink : paper),action);
    const padGuide = '[DH] Size   [X] '+(state.enlarged ? 'Shirt' : 'Zoom')+'   [B] Back';
    const guide = message || (input === 'pad' ? padGuide : input === 'keys' ? '{←} {→} Size    {esc} Back' : '');
    if (guide) line(hintSpans(guide,message ? gold : mint),{x:left,y:action.y+action.h,w:width,h:14*u});
  }, decorateRects);
  return {mesh,targets,region,unit:u};
}
