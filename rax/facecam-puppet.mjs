import { model, smallWidth } from './paint.mjs';
import { paintProfile } from './profile.mjs';

export const SIDE = 84;
const INK = 0x21182e, PAPER = 0xfff8ed;

// The chest is cropped by the bottom of the world. Slide left of a
// control or shrink in place, never float the crop above the controls.
export function puppetSlot(pack, width, height, {safeX, unit}) {
  const min = 36*unit;
  const desired = Math.max(min, Math.min(108*unit, Math.round(Math.min(width,height)*.28)));
  for (let side = desired; ; side = Math.max(min,side-6*unit)) {
    // Reserve the caption above the hair even while tracking, so losing
    // the face for a moment doesn't resize or move the puppet.
    const h = side + 10*unit, right = width-safeX-side;
    const box = {x:right, y:height-h, w:side, h};
    if (right >= safeX && box.y >= height*.45) {
      if (pack.clear(box)) return pack.claim('facecam',box);
      let bestX = -Infinity;
      for (const r of pack.taken) {
        const x = Math.floor(r.x-side-2*unit);
        if (x < safeX || x+side < width/2 || x >= right || x <= bestX) continue;
        box.x = x;
        if (pack.clear(box)) bestX = x;
      }
      if (bestX >= safeX) return pack.claim('facecam',{...box,x:bestX});
    }
    if (side === min) break;
  }
  return null;
}

// Like the avatar in the world, the face is made of flat ink patches in
// head space. Keep the eyelids independent and open the jaw below the lip.
function expression(p, light, keep, hideEyes) {
  return model(({rect}) => {
    const dark = light ? PAPER : INK;
    const bar = (x,y,w,h,ink,z=.19) => rect(x-w/2,y-h/2,z,w,h,ink);
    if (!hideEyes) for (const side of [-1,1]) {
      const x = side*.092, blink = side < 0 ? p.left : p.right;
      const h = .016+.067*(1-blink);
      if (light) bar(x,1.625,.108,h+.019,PAPER,.187);
      bar(x,1.625,.09,h,INK);
      if (h > .028) {
        const glint = Math.min(h-.012,.029);
        bar(x+.026*p.gazeX,1.625+(h-glint)*.4*p.gazeY,glint,glint,PAPER,.193);
      }
      bar(x,1.704+.03*p.brow,.075,.013,dark);
      if (p.smile > .31) bar(side*.132,1.56,.047,.018,0xff7497);
    }
    const w = Math.max(.044, .108+.044*p.smile-.054*p.pucker);
    const h = .018+.088*p.jaw+.017*p.pucker, y = 1.518-h/2;
    if (light) bar(0,y,w+.018,h+.018,PAPER,.187);
    bar(0,y,w,h,INK);
    if (p.jaw > .21) bar(0,y-h*.29,w*.65,h*.33,0xff7193,.193);
    if (p.smile > .26 && h > .035) bar(0,y+h*.3,w*.86,.016,PAPER,.194);
    if (Math.abs(p.smile) > .16) for (const side of [-1,1])
      bar(side*w/2,1.51+.023*p.smile,.022,.016+.014*Math.abs(p.smile),dark);
  }, undefined, keep);
}

export function puppetPixels(target, {pose:p}, fighter, hair, phones, keep = {}) {
  const {pixels, depth} = target;
  pixels.fill(-1);
  depth.fill(-Infinity);
  const cy = Math.cos(p.yaw), sy = Math.sin(p.yaw);
  const cp = Math.cos(p.pitch), sp = Math.sin(p.pitch);
  const cr = Math.cos(p.roll), sr = Math.sin(p.roll);
  const top = Math.max(phones ? 2.01 : 1.93, hair ? 1.99+(hair.lift || 0)*1.55 : 0);
  const chest = 1.055, scale = (SIDE-2) / (top-chest);
  const pivot = 1.54, neck = SIDE - (pivot-chest)*scale, lean = .082*p.lean;
  // Upper arms hang along local +Z. Rotate the chest under the neck,
  // lifting the shoulders without lifting the chin along with them.
  const bc = Math.cos(p.bodyYaw), bs = Math.sin(p.bodyYaw);
  const rc = Math.cos(p.bodyRoll), rs = Math.sin(p.bodyRoll);
  function body(mesh, shoulder = 0) {
    paintProfile(target, mesh, i => {
      const x = mesh[i]+shoulder;
      const y = shoulder ? 1.21-mesh[i+2] : mesh[i+1];
      const z = shoulder ? mesh[i+1] : mesh[i+2];
      const across = bc*x+bs*z, rise = y-1.21;
      const collar = Math.min(1, Math.max(0, (y-1.26)/.12));
      const shift = lean * Math.min(1, Math.max(0, (y-chest)/.32));
      const side = across*rc - rise*rs*(1-collar) + shift;
      const height = y + (across*rs + rise*(rc-1) + .092*p.shrug)*(1-collar);
      return [SIDE/2 + side*scale, SIDE - (height-chest)*scale, bc*z-bs*x];
    }, true);
  }
  body(fighter.torso);
  body(fighter.upperArm, -.21);
  body(fighter.upperArm, .21);
  function part(mesh, surface) {
    paintProfile(target, mesh, i => {
      const x = mesh[i], height = mesh[i+1];
      const y = height - pivot - (surface === 'head' ? Math.max(0, 1.53-height)*.26*p.jaw : 0);
      // Curve the patches around the cheeks. With a flat card the far eye
      // and the chin would float clear of the silhouette on a sharp turn.
      const patch = surface === 'face';
      const z = patch ? .17 - 1.9*(x*x + (height-1.59)**2) : mesh[i+2];
      const right = cy*x+sy*z, ahead = cy*z-sy*x;
      const up = cp*y+sp*ahead;
      const depth = patch ? mesh[i+2] + .05 : cp*ahead-sp*y;
      return [SIDE/2 + (lean+cr*right-sr*up)*scale, neck - (sr*right+cr*up)*scale, depth];
    }, true);
  }
  part(fighter.head, 'head');
  if (hair) part(hair.mesh);
  if (phones) part(phones);
  part(expression(p, fighter.lightMouth, keep, hair?.hideEyes), 'face');
  for (let i=0; i<pixels.length; i++) {
    if (pixels[i] >= 0) {
      // Bound the ink cache even when a gradient moves a fraction of a pixel.
      pixels[i] = (pixels[i] & 0xf0f0f0) | 0x080808;
    } else if (depth[i-SIDE] > -Infinity || depth[i+SIDE] > -Infinity ||
        (i%SIDE && depth[i-1] > -Infinity) || (i%SIDE !== SIDE-1 && depth[i+1] > -Infinity)) {
      pixels[i] = INK;
    }
  }
  return pixels;
}

// One small reusable depth buffer and one HUD mesh per enabled view. Submit
// solid runs through the normal HUD path on Canvas, WebGL and WebGPU alike.
export function createPuppet() {
  const target = {cols:SIDE,rows:SIDE,pixels:new Int32Array(SIDE*SIDE),depth:new Float32Array(SIDE*SIDE)};
  const face = {}, hud = {};
  let last = -Infinity, key, cached;
  return (frame, fighter, hair, phones, box, W, H, unit, now) => {
    const {x,y,w,h} = box;
    const next = [frame.state, frame.sharing, frame.publicK, frame.look?.handle, fighter.key, x,y,w,h,W,H,unit].join('|');
    if (key === next && cached.hair === hair && cached.phones === phones && now >= last && now-last < 32) return cached.mesh;
    const pixels = puppetPixels(target, frame, fighter, hair, phones, face);
    const text = frame.state === 'remote' ? '@' + frame.look.handle
      : frame.sharing && frame.state === 'live' ? 'LIVE'
      : {preview:frame.publicK ? 'K go live' : 'K start cam',starting:'cancel',search:'no face'}[frame.state];
    const scale = w/SIDE;
    const mesh = model(({rect,small}) => {
      const left = x-W/2, bottom = H/2-y-h;
      const pixel = (dx,dy,sw,sh,ink,z) => rect(-left-dx-sw,bottom+dy,z,sw,sh,ink);
      for (let row=0; row<SIDE; row++) {
        for (let col=0; col<SIDE;) {
          const start = col, ink = pixels[row*SIDE+col++];
          while (col<SIDE && pixels[row*SIDE+col] === ink) col++;
          if (ink < 0) continue;
          const a = Math.round(start*scale), b = Math.round(col*scale);
          const top = Math.round(row*scale), foot = Math.round((row+1)*scale);
          if (b>a && foot>top) pixel(a,w-foot,b-a,foot-top,ink,.000004);
        }
      }
      if (text) {
        const u = Math.min(unit, w/(smallWidth(text)+4));
        const span = (smallWidth(text)+4)*u;
        pixel((w-span)/2,w,span,10*u,INK,.000003);
        small(text,left+w/2,bottom+w+8*u,0,u,frame.state === 'preview' || frame.state === 'remote' ? 0x84ffcf : 0xffda86);
      } else {
        // A mint camera lamp stays visible even when the face is still.
        pixel(w-10*unit,4*unit,10*unit,7*unit,INK,.000002);
        pixel(w-9*unit,5*unit,5*unit,5*unit,0x84ffcf,0);
        pixel(w-3*unit,6*unit,2*unit,3*unit,0x84ffcf,0);
      }
    }, undefined, hud);
    cached = {hair, phones, mesh};
    key = next;
    last = now;
    return mesh;
  };
}
