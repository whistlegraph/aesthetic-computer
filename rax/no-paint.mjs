// Origin, between the saber rack and the flower. Positive lateral distance
// goes left when walking out toward the bank. The screen and both button
// faces tilt with the marble. Each centre is on the front at rest.
import {panelHit} from './panel.mjs';
const yaw = 146, rad = yaw * Math.PI / 180;
const nx = Math.sin(rad), nz = Math.cos(rad);
const at = (r, side) => ({x: r*nx + side*nz, z: r*nz - side*nx});
export const paintScreen = Object.freeze({
  ...at(12.77,0), y:2.72, yaw, pitch:28, w:2.92,h:2.92,cols:128,rows:128,
  id:'no-paint', contains:()=>false, // Output only. Never takes the aim or locks a player.
});
const tilt=paintScreen.pitch*Math.PI/180;
export const paintPads = ['no','paint'].map((action,i)=>Object.freeze({
  ...at(11.5,i ? -.8:.8), y:.9, yaw, pitch:paintScreen.pitch, w:1.44, h:.84, cols:1, rows:1,
  corner:.12,
  action, id:'paint-'+action, text:i ? 'Paint':'No', color:i ? 0x128249:0xc62239,
  flash:i ? 0x19ad65:0xf44152,
}));
export const paintApproach = (seat,portrait=false) => at(portrait ? 8.56 : 7.8, (seat%2 ? -1:1)*.43);
// The cartridge build imports this order and checks it against the brush
// library. Saved marks address it by turn, so keep this order stable.
export const paintOrder=Object.freeze([
  'line','softy','stamp','bubbles','mirror','rect','spin','caterpillar','bits',
  'invert','triangle','walker','breathe','ellipse','frame','scroll','shape',
  'vignette','build','blur','wafer','dark-window','rainbow','grid-worm',
  'zoom','aura','banner','noise','wipe','flip','saturate','contrast',
  'recurse','turn','sharpen','quicksand','light-bump',
]);
export const paintLimit=paintOrder.length, lastFrame=144, between=18, exhibition=600;

// A jumper reaches the lip with the front of the body. Keep the gap
// between buttons so a jump centred in the gap never chooses a side.
export function onPaintPad(pad,x,z,feet=0,radius=.4) {
  const dx=x-pad.x, dz=z-pad.z, depth=dx*nx+dz*nz;
  const half=pad.h/2, back=half*Math.sin(tilt);
  if (feet>pad.y+half*Math.cos(tilt)) return false;
  const front=Math.max(-back,(feet-pad.y)*Math.tan(tilt))-radius;
  const u=pad.w/2-Math.abs(dx*nz-dz*nx);
  const v=Math.min(depth-front,back-depth);
  return u>=0 && v>=0 && u+v>=pad.corner;
}
export function canReachPad(body, pad) {
  return !!body?.alive && !body.skyEntry && !body.seaTicks && !body.swimming &&
    !body.frozen && !body.bike && !body.balloon && !body.trampoline &&
    Math.hypot(body.x-pad.x,body.z-pad.z)<5.7 && body.y>0 && body.y<3.65;
}

export function aimPaintPad(eye, ray) {
  if (!eye || !ray) return;
  return paintPads.find(pad=>{
    const hit=panelHit(pad,eye,ray,7);
    return hit && Math.min(hit.x,1-hit.x)*pad.w+Math.min(hit.y,1-hit.y)*pad.h>=pad.corner;
  });
}

// A stroke finishes and rests. An effect keeps moving until somebody
// answers. Only constant-time, seekable effects may use an unbounded clock.
const strokes=new Set(['line','softy','rect','caterpillar','bits','triangle','ellipse','shape',
  'build','wafer','grid-worm','banner']);
export function paintFrame(age,turn=0) {
  if (age<between) return -1;
  const t=age-between+1, name=paintOrder[turn%paintLimit];
  if (strokes.has(name)) return Math.min(lastFrame,t);
  // All three Spin speeds complete a whole number of rotations in 36 s.
  if (name==='spin') return 1+(t-1)%2160;
  return t;
}
