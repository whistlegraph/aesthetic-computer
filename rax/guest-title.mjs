// A single sign for the guest's live pairing address. Only its lights and
// KidLisp volumes move. The code is a fixed grid with four clear modules.
import { model, smallWidth, tint } from './paint.mjs';
import { drawTitlePad, titlePadArt } from './title-pad.mjs';
import { raxMark, raxMarkTiny } from './rax-mark.mjs';
import { parseSource, sourceFrame } from './object-language.mjs';
import { overlayGoo } from './goo.mjs';
import { drawSpans, hintSpans, padLayoutShown, smallSpanWidth } from './highlight.mjs';
import { SYMBOLS, symbolSquares } from './symbols.mjs';

const word = raxMark({ glitch: 0, shadow: false });
const domain = raxMarkTiny({ suffix: '.ac' });
const margin = 4;
const padWidth = 62, padHeight = 38;
const ink = 0x210c22;
const lamps = [0xff4679, 0xffad37, 0xffeb61, 0x45ffde, 0x5dadff, 0xf579ff];

// A pair of glass columns, in the same units and object dialect as Raxbox.
// Each droplet can separate from the column and merge back into it.
const lava = `
; Twin glass columns
(let t (* tau (/ time 6)))
(material gloss)
(ink 221 245 255)
(goo .55
  (orb -3.15 4.08 .1 .79 6)
  (move (* .20 (sin t)) (* .32 (cos t)) .06 (orb -3.44 5.04 0 .61 6))
  (move (* .29 (cos t)) (* .65 (sin t)) (* .44 (cos t)) (orb -3.6 6.29 0 .38))
  (move .12 (* .37 (sin t)) .15 (orb -3.28 3.03 0 .52 6))
  (move (* .34 (cos t)) (* .54 (cos t)) -.22 (orb -3.41 1.94 0 .36))
  (move .16 (* .35 (sin t)) .2 (orb -4.45 4.36 0 .24))
  (move (* .32 (cos t)) (* .54 (sin t)) 0 (orb -4.06 2.69 0 .17)))
(goo .55
  (orb 3.19 4.17 .12 .81 6)
  (move (* .23 (sin t)) (* .27 (sin t)) .1 (orb 3.45 5.2 0 .59 6))
  (move (* .2 (cos t)) (* .65 (cos t)) (* .38 (sin t)) (orb 3.57 6.42 0 .36))
  (move .1 (* .4 (cos t)) .21 (orb 3.25 3.04 0 .61 6))
  (move (* .35 (cos t)) (* .53 (sin t)) -.19 (orb 3.56 1.81 0 .39))
  (move -.2 (* .52 (cos t)) 0 (orb 4.56 4.46 0 .25))
  (move (* .22 (cos t)) (* .54 (sin t)) .2 (orb 4.06 2.8 0 .16)))`;
let shape;


// The TV has one code. Switching to Steam only replaces the visible sign,
// leaving the live sign-in ticket on its existing device connection.
export const steamCard = { url:'https://rax.ac/steam', address:'steam' };

// The icon and the return action share one fixed hit target. The controller
// diagram and other movable HUD elements must leave this corner free.
let lastSteam;
export function steamControl(W, H, mode, pixelScale, right, bottom) {
  const key = [W,H,mode,pixelScale,right,bottom,padLayoutShown()].join('/');
  if (lastSteam?.key === key) return lastSteam;
  const web = mode === 'link', back = mode === 'scan';
  const unit = web ? Math.min(2,Math.max(1,Math.round(2/pixelScale))) : W>=600 && H>=300 ? 2 : 1;
  const size = SYMBOLS.steam.length * unit;
  const badge = hintSpans('[X]');
  const row = size + (web ? 0 : smallSpanWidth(badge,unit) + 2*unit);
  const press = Math.ceil(44/pixelScale);
  const w = Math.max(row,press), h = Math.max(size,press);
  const at = {x:W-right-w, y:H-bottom-h, w, h};
  if (at.x < right || at.y < bottom) return null;
  const left = at.x-W/2 + Math.floor((w-row)/2);
  const top = H/2-at.y - Math.floor((h-size)/2);
  const mesh = model(({rect:raw,small,text})=>{
    const rect = (x,y,z,w,h,c)=>raw(-x-w,y,z,w,h,c);
    if (!web) {
      const spans = back ? hintSpans('[B] Back') : badge;
      drawSpans({rect,small,text},spans,left+smallSpanWidth(spans,unit)/2,
        top-7*unit,unit,{tiny:true});
    }
    if (!back) symbolSquares('steam',0x102443,(x,y,c)=>
      rect(left+row-size+x*unit,top-(y+1)*unit,0,unit,unit,c));
  });
  return lastSteam = { key, at, mesh };
}

// Fit the action around the pad and the fixed scan area, including in a split.
let lastPlay;
export function guestPlayHint(pack, W, H) {
  const spans = hintSpans('[START] play', 0xffe566);
  for (let u = W >= 600 && H >= 300 ? 2 : 1; u >= 1; u--) {
    const w = smallSpanWidth(spans, u) + 4*u, h = 14*u;
    const at = pack.reserve('guest-start', 'br', w, h);
    if (!at) continue;
    const key = [W,H,u,at.x,at.y,padLayoutShown()].join('/');
    if (lastPlay?.key !== key) {
      const mesh = model(({rect:raw,small,text}) => {
        const rect = (x,y,z,w,h,c) => raw(-x-w,y,z,w,h,c);
        const left = at.x-W/2, top = H/2-at.y;
        rect(left,top-h,.000004,w,h,ink);
        drawSpans({rect,small,text},spans,left+w/2,top-4*u,u,{tiny:true,shadow:null});
      });
      lastPlay = {key,mesh};
    }
    return lastPlay.mesh;
  }
}

// Reserve the title and its lamps together before placing any world labels.
// A narrow split view drops the wings before shrinking the QR.
export function titleLayout(pack, W, H, cells, hud, address = '0000', withPad = false, steam = null, corner = false) {
  const addressWidth = domain.w + 1 + smallWidth('/'+address);
  const across = W - 2 * hud.safeX, tall = H - 2 * hud.safeY;
  const n = cells.length + 2 * margin;
  // In a tall split the sign fills the width. Leave the bottom row for
  // the controls and reduce the lettering before reducing the QR pitch.
  const controlTop = steam ? steam.y-2*(hud.unit || 1) : H-hud.safeY;
  const footer = {x:0, y:controlTop-padHeight, w:W, h:H-controlTop+padHeight};
  // A TV following a player leaves the middle clear. Snap to whole modules
  // and hold the sign still in the corner even as the player moves.
  const start = corner ? Math.max(1, Math.round(Math.min(across * .26, H * .29) / n))
    : Math.floor(Math.min(across * .84, H * .47) / n);
  const stage = {x:W/3, y:H*.25, w:W/3, h:H*.5};
  for (let pitch = start; pitch >= 1; pitch--) {
    const size = pitch * n, rim = Math.max(3, Math.round(.052 * size));
    const fullScale = Math.max(1, Math.floor((size + 2 * rim) / word.w));
    const font = Math.max(1, Math.floor(size / addressWidth));
    const gap = Math.max(3, Math.round(size * .052));
    const wings = Math.ceil(1.86 * size);
    const labelW = addressWidth * font;
    const compact = Math.max(size + 2 * rim, labelW) + 4;
    for (const w of corner ? [compact] : [wings, compact]) {
      if (w > across) continue;
      const below = withPad && !corner && (across - w)/2 < padWidth + 2*(hud.unit || 1);
      let scale = fullScale, rise, at;
      for (; scale >= (below ? 1 : fullScale); scale--) {
        rise = Math.max(1, Math.round(scale * .83));
        const h = rise*word.h + scale + gap + size + 2*rim + gap + 9*font;
        if (h > tall) continue;
        const x = corner ? hud.safeX : Math.round((W-w)/2);
        const y = corner ? hud.safeY : Math.round((H-h)/2);
        const avoid = below ? [footer] : steam ? [steam] : [];
        if (corner) avoid.push(stage);
        at = pack.place('guest-title', {x,y,w,h}, {avoid});
        if (at) break;
      }
      if (!at) continue;
      // Claim the switch only when the full sign fits. The compact pairing
      // fallback has no Steam QR mode.
      if (steam) pack.claim('steam-link',steam);
      const brandH = rise * word.h + scale;
      const cx = at.x + Math.floor(w/2);
      const qr = { x: cx - Math.floor(size/2), y: at.y + brandH + gap + rim, w: size, h: size };
      // At one pixel per module the address extends past the frame.
      const labelX = cx - Math.round(labelW/2);
      const x = Math.min(qr.x-rim, labelX), right = Math.max(qr.x+size+rim, labelX+labelW);
      const rect = { x, y: qr.y-rim, w: right-x, h: at.y+at.h-qr.y+rim };
      return { at, cx, qr, rect, rim, pitch, scale, rise, font, wings: !corner && w === wings };
    }
  }
  return withPad && !corner ? titleLayout(pack,W,H,cells,hud,address,false,steam) : null;
}

function paintCode(W, H, layout, cells, pair) {
  const { qr, pitch, font, cx } = layout;
  return model(({ rect, small }) => {
    const paint = (x,y,z,w,h,c) => rect(-x-w,y,z,w,h,c);
    // Like AC share, shade by cell. Keep the full scan margin light, but
    // use two rows of tinted pixels around the smaller white border.
    const light = [0xfffdf2,0xfffaa8,0xffecfa,0xd6fffa];
    const dark = [0x09051a,0x280d37,0x151329,0x2d0738];
    const n = cells.length + margin*2;
    for (let y=0; y<n; y++) for (let x=0; x<n; x++) {
      const edge = Math.min(x,y,n-1-x,n-1-y);
      const shade = ((x*73 ^ y*151 ^ x*y*37) >>> 2) & 3;
      const color = edge < 2 ? [0xeadcff,0xffdcf5,0xffedaa,0xccfaff][shade] :
        edge < margin ? 0xfffdf5 : (cells[y-margin][x-margin] ? dark : light)[shade];
      paint(qr.x-W/2+x*pitch, H/2-qr.y-(y+1)*pitch, 0, pitch, pitch, color);
    }
    const suffix = pair.address ? '/' + pair.address : String(pair.number ?? '');
    const width = ((pair.address ? domain.w+1 : 0) + smallWidth(suffix))*font;
    const left = cx - W/2 - Math.round(width/2);
    const top = H/2 - layout.at.y - layout.at.h + 8*font;
    paint(left-font,top-8*font,.000004,width+2*font,9*font,ink);
    const label = (dx,dy,z,shade) => {
      let pen = left+dx;
      if (pair.address) {
        for (const p of domain.pixels)
          paint(pen+p.x*font,top+dy-p.y*font,z,font,font,shade ?? parseInt(p.color.slice(1),16));
        pen += (domain.w+1)*font;
      }
      for (let i=0; i<suffix.length; i++) {
        const width = smallWidth(suffix[i])*font;
        const color = suffix[i] === '/' ? 0xffb5df : i <= 2 ? 0xbaffed : 0xdcf5ff;
        small(suffix[i], pen+width/2, top+dy, z, font, shade ?? color);
        pen += width + font;
      }
    };
    const edge = Math.max(1,Math.round(font*.45));
    for (const [dx,dy] of [[-edge,0],[edge,0],[0,edge],[0,-edge],[edge,-2*edge]]) label(dx,dy,.000003,ink);
    label(0,0,0);
  });
}

function lights(W, H, layout, frame, bump, still) {
  const { at, cx, qr, rim, scale, rise, wings } = layout;
  const phase = frame / 32;
  return model(({rect, quad}) => {
    // Screen pixels, top down. Cast an extruded edge behind each logo pixel.
    const fill = (x,y,w,h,c,z=0) => rect(W/2-x-w,H/2-y-h,z,w,h,c);
    const depth = Math.max(1,Math.floor(scale*.58));
    const reach = Math.round(depth*Math.cos(2*Math.PI*phase));
    const left = cx - Math.round((word.w*scale + reach) / 2);
    for (const p of word.pixels) {
      const col = parseInt(p.color.slice(1), 16);
      const x = left + p.x*scale, y = at.y + 1 + p.y*rise;
      const glint = Math.max(0, 1-Math.abs(p.x + p.y*.44 - 34*phase + 4)/3);
      const point = (dx,dy,back) => [W/2-x-dx-back*reach,H/2-y-dy-back*depth,.000001 + back*.000003];
      fill(x-1+Math.min(0,reach),y-1,scale+Math.abs(reach)+2,rise+depth+2,ink,.000005);
      const side = reach > 0 ? scale : 0;
      if (reach) quad(point(side,0,0),point(side,rise,0),point(side,rise,1),point(side,0,1),tint(col,.54));
      quad(point(0,rise,0),point(scale,rise,0),point(scale,rise,1),point(0,rise,1),tint(col,.31));
      fill(x,y,scale,rise,0xffffff ^ tint(0xffffff ^ col,1-.9*glint));
    }
    const x = qr.x-rim, y = qr.y-rim, a = qr.w+2*rim;
    const edge = Math.max(1,Math.floor(rim/5));
    fill(x,y+edge,a,a+edge,ink,.000006);
    const push = still ? 0 : Math.round(edge*bump);
    fill(x-push,y-push,a+2*push,a+2*push,bump ? 0xfff5b2 : 0xe62268,.000005);
    fill(x+edge,y+edge,a-2*edge,a-2*edge,bump ? 0xc53781 : 0x5c092d,.000004);
    fill(x+rim-edge,y+rim-edge,a-2*(rim-edge),a-2*(rim-edge),0xffc459,.000003);
    const step = Math.max(1,Math.round((a-rim)/(1.25*rim)));
    const bulb = Math.max(1,Math.floor(rim*.54));
    for (let side=0; side<4; side++) for (let i=0; i<step; i++) {
      const t = Math.round(i*(a-rim)/step);
      const dx = [t,a-rim,a-rim-t,0][side], dy = [0,t,a-rim,a-rim-t][side];
      const bx = x+dx+Math.floor((rim-bulb)/2), by = y+dy+Math.floor((rim-bulb)/2);
      const n = i+side*step, hot = (n-frame+32)%4 === 0 ||
        (bump > 0 && (still || Math.abs((n%step)/step - (1-bump)) < .22));
      fill(bx,by,bulb,bulb,hot ? 0xfffaca : lamps[Math.floor(n*6/(4*step))],.000002);
      if (hot && bulb>2) {
        fill(bx-1,by+1,bulb+2,bulb-2,0xffffff);
        fill(bx+1,by-1,bulb-2,bulb+2,0xffffff);
      }
    }
    if (wings) for (const dir of [-1,1]) {
      const mid = at.y + Math.round(word.h * rise / 2);
      const r = Math.max(2,Math.round(scale*(1.45+.43*Math.sin(2*Math.PI*phase*2+dir))));
      const sx = cx + dir*Math.round(qr.w*.71);
      for (let i=-r; i<=r; i++) {
        const d = Math.round(r*.56*(1-Math.sqrt(Math.abs(i/r)))**2);
        fill(sx-d,mid+i,2*d+1,1,Math.abs(i)<r*.32 ? 0xffffff : 0xffda59);
      }
    }
  });
}

// Keep the diagram right-aligned above the switch, even when the rest of
// the HUD pulses. Try smaller whole pixels before omitting it.
export function padLayout(pack, W, H, steam = null, gap = 2) {
  for (let u=Math.max(1,Math.round(Math.min(W/260,H/148))); u>=1; u--) {
    const w = padWidth*u, h = padHeight*u;
    if (steam) {
      const at = {x:steam.x+steam.w-w, y:steam.y-h-gap, w, h};
      if (at.x < 0 || at.y < 0 || !pack.clear(at)) continue;
      pack.claim('title-pad',at);
      return {...at,u};
    }
    const at = pack.reserve('title-pad','br',w,h);
    if (at) return {...at,u};
  }
}

function padMesh(W,H,{x,y,u},buttons,lx,ly,rx,ry,lt,rt,id,colour) {
  return model(({rect}) => {
    let depth = .0005;
    const box = (i,j,w,h,c) => rect(W/2-x-(i+w)*u,H/2-y-(j+h)*u,depth-=.000001,w*u,h*u,c);
    const on = i => buttons & (1<<i);
    const art = titlePadArt(id);
    if (art) return drawTitlePad(box, art.sprite, art.ink, colour, on, lx, ly, rx, ry, lt, rt);
    const bright = 0xffef8b, rim = 0xd8dcff, base = 0x373151, slot = 0x130d27;
    const disc = (i,j,r,c) => {
      box(i-r+1,j-r,2*r-1,2*r+1,c);
      box(i-r,j-r+1,2*r+1,2*r-1,c);
    };
    // Stepped grips, with a narrow dark edge against a bright sky.
    for (const [d,c] of [[2,slot],[1,rim],[0,base]]) {
      box(10-d,7-d,42+2*d,20+2*d,c);
      for (let k=0;k<5;k++) for (const side of [0,1]) {
        const a=8-k, w=10+Math.min(k,4-k)*2;
        box((side ? 62-a-w : a)-d,9+k*5-d,w+2*d,6+2*d,c);
      }
    }
    for (const [i,x,level] of [[0,10,lt],[1,41,rt]]) {
      box(x-1,0,13,5,slot);
      box(x,1,11,3,base);
      if (level) box(x,1,level,3,0x72fbed);
      box(x-2,5,15,3,slot);
      box(x-1,5,13,2,on(4+i) ? bright : 0x9398c5);
    }
    for (const [i,j,dx,dy,b] of [[14,15,lx,ly,10],[37,23,rx,ry,11]]) {
      disc(i,j,5,slot);
      disc(i+dx,j+dy,3,on(b) ? bright : dx || dy ? 0x72fbed : 0x969bc6);
      box(i+dx-1,j+dy-1,3,3,on(b) ? 0xff8435 : base);
    }
    for (const [i,j,b] of [[23,21,12],[23,27,13],[20,24,14],[26,24,15]]) {
      box(i-2,j-2,5,5,slot);
      box(i-1,j-1,3,3,on(b) ? bright : rim);
    }
    for (const [i,j,b,c] of [[48,20,0,0x77e492],[53,15,1,0xff6e89],[43,15,2,0x6ac2ff],[48,10,3,0xffd76b]]) {
      disc(i,j,3,on(b) ? 0xffffff : slot);
      disc(i,j,2,on(b) ? 0xffffff : c);
      if (on(b)) box(i-1,j-1,3,3,c);
    }
    disc(30,11,2,on(16) ? bright : 0x8881aa);
    box(21,14,6,4,slot);
    box(22,15,4,2,on(8) ? bright : rim);
    box(34,14,6,4,slot);
    for (let k=0;k<3;k++) box(35,14+2*k,4,1,on(9) ? bright : rim);
    if (on(17)) box(29,17,3,2,bright);
  });
}

// The sticks are already calibrated. Keep a light push visible even when
// rounding three pixels of travel would leave the cap at the centre.
function stickPixels([x,y]) {
  const length = Math.hypot(x,y);
  const scale = length ? Math.max(3, 1/length) : 0;
  return [Math.round(x*scale), Math.round(y*scale)];
}

export function makeGuestTitle(W, H, layout, cells, pair, padAt) {
  const code = paintCode(W, H, layout, cells, pair);
  const { qr, cx, wings } = layout;
  let last, marquee, lastPad, pad;
  if (wings) shape ??= parseSource(lava);
  return (projector, now, still, input) => {
    const frame = still ? 0 : Math.floor(now * 32 / 3000) % 32;
    const bump = Math.ceil((input?.bump || 0)*8)/8;
    const state = frame + bump*32;
    if (state !== last) {
      marquee = lights(W, H, layout, frame, bump, still);
      last = state;
    }
    if (input && padAt) {
      const {buttons,LS,RS,LT,RT} = input;
      const pose = [buttons,...stickPixels(LS),...stickPixels(RS),
        Math.ceil(LT*11),Math.ceil(RT*11),input.id,input.colour];
      if (!lastPad || pose.some((v,i)=>v!==lastPad[i])) {
        pad = padMesh(W,H,padAt,...pose);
        lastPad = pose;
      }
      projector.overlay(pad,W,H);
    }
    if (wings) {
      const { vertices } = sourceFrame(shape, still ? 0 : now/1000);
      const move = input && !still;
      const d = i => Number(!!(input.buttons & (1<<i)));
      const dx = move ? input.LS[0]+d(15)-d(14) : 0;
      const dy = move ? input.LS[1]+d(13)-d(12) : 0;
      const scale = move ? 1 + input.RS[0]*.10 + bump*.045 : 1;
      overlayGoo(projector, vertices, W, H, cx+dx*qr.w*.047,
        qr.y+qr.h/2+(dy+(move ? input.RS[1] : 0))*qr.h*.08, qr.w*scale/5.6, 4.1);
    }
    projector.overlay(marquee, W, H);
    projector.overlay(code, W, H);
  };
}
