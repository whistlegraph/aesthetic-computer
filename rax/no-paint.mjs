// Origin, between the saber rack and the flower. Positive lateral distance
// goes left when walking out toward the bank. The two pads fit on the flat
// marble, outside the trampoline and clear of the climbing part of the wall.
const yaw = 146, rad = yaw * Math.PI / 180;
const nx = Math.sin(rad), nz = Math.cos(rad);
const at = (r, side) => ({x: r*nx + side*nz, z: r*nz - side*nx});
export const paintScreen = Object.freeze({
  ...at(12.77,0), y:2.58, yaw, pitch:28, w:2.92,h:2.92,cols:128,rows:128,
  id:'no-paint', contains:()=>false, // Output only. Never takes the aim or locks a player.
});
export const paintPads = ['no','paint'].map((action,i)=>Object.freeze({
  ...at(9.46,i ? -.94:.94), y:.105, yaw, w:1.68, d:1.18,
  action, id:'paint-'+action, text:i ? 'Paint':'No', color:i ? 0x128249:0xc62239,
  flash:i ? 0x19ad65:0xf44152,
}));
export const paintApproach = (seat,portrait=false) => at(portrait ? 6.02 : 6.46, (seat%2 ? -1:1)*.43);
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

export function onPaintPad(pad,x,z,margin=0) {
  const dx=x-pad.x, dz=z-pad.z;
  const u=pad.w/2+margin-Math.abs(dx*nz-dz*nx);
  const v=pad.d/2+margin-Math.abs(dx*nx+dz*nz);
  return u>=0 && v>=0 && u+v>=.12;
}
export function canReachPad(body, pad) {
  return !!body?.alive && !body.skyEntry && !body.seaTicks && !body.swimming &&
    !body.frozen && !body.bike && !body.balloon && !body.trampoline &&
    Math.hypot(body.x-pad.x,body.z-pad.z)<4.5 && body.y>0 && body.y<3.65;
}

export function aimPaintPad(eye, ray) {
  if (!eye || !ray || ray.y>=-.001) return;
  const t=(paintPads[0].y-eye.y)/ray.y;
  if (t<=0 || t>7) return;
  return paintPads.find(pad=>onPaintPad(pad,eye.x+t*ray.x,eye.z+t*ray.z,.045));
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
