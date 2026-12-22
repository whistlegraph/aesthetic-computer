// The square cartridge and its controls share one plane. Anchor the bottom
// row at jumping height on the southeast bank, with positive side to the left.
import {panelHit,BOWL_SCREEN_REACH} from './panel.mjs';
import {STONE_TRIM,WALK} from './bowl-walk.mjs';
const yaw = 146, rad = yaw * Math.PI / 180;
const nx = Math.sin(rad), nz = Math.cos(rad);
const at = (r, side) => ({x: r*nx + side*nz, z: r*nz - side*nx});
const pitch=34, tilt=pitch*Math.PI/180;
const cols=128, bar=32, rows=cols+bar, pixel=1.5/cols;
const radius=12.2, height=1.18, lift=cols*pixel/2;
export const paintScreen = Object.freeze({
  ...at(radius+lift*Math.sin(tilt),0), y:height+lift*Math.cos(tilt),
  id:'no-paint', label:'No Paint', yaw,pitch,cols,rows,
  w:cols*pixel,h:rows*pixel,fw:cols*pixel+STONE_TRIM,fh:rows*pixel+STONE_TRIM,
});
export const paintPads = ['no','paint'].map((action,i)=>{
  const box={x:i ? cols/2+1 : 0, y:cols, w:cols/2-1, h:bar};
  return Object.freeze({
    ...at(radius,(cols/2-box.x-box.w/2)*pixel), y:height, w:box.w*pixel, h:box.h*pixel,
    action, id:'paint-'+action, text:i ? 'Paint':'No', box,
  });
});
export function paintPadAt(x,y) {
  return paintPads.find(({box:b})=>x>=b.x && x<b.x+b.w && y>=b.y && y<b.y+b.h);
}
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

// A turn is also the cartridge's brush and random seed. Pass over the other
// entries so even an old cartridge replays every saved mark unchanged.
const drawing = new Set(['line','softy','stamp','rect','triangle','ellipse']);
export function nextPaintTurn(turn, kept) {
  for (let step=1; step<=paintOrder.length; step++) {
    const brush=paintOrder[(turn+step)%paintOrder.length];
    if (drawing.has(brush) || (brush==='spin' && kept>=2)) return turn+step;
  }
}

// A jumper reaches the lip with the front of the body. Keep the gap
// between buttons so a jump centred in the gap never chooses a side.
export function onPaintPad(pad,x,z,feet=0,radius=.4) {
  const dx=x-pad.x, dz=z-pad.z, depth=dx*nx+dz*nz;
  const half=pad.h/2, back=half*Math.sin(tilt);
  if (feet>pad.y+half*Math.cos(tilt)) return false;
  const front=Math.max(-back,(feet-pad.y)*Math.tan(tilt))-radius;
  const u=pad.w/2-Math.abs(dx*nz-dz*nx);
  const v=Math.min(depth-front,back-depth);
  return u>=0 && v>=0;
}
export function canReachPad(body, pad) {
  // Only swimmers overboard have seaTicks. A tilted pool can lift a
  // swimmer's eyes half a metre above the rim.
  return !!body?.alive && !body.skyEntry && !body.seaTicks &&
    !body.frozen && !body.bike && !body.balloon && !body.trampoline &&
    Math.hypot(body.x-pad.x,body.z-pad.z)<5.7 && body.y>0 && body.y<(body.swimming ? WALK.y+.5 : 3.65);
}

// `at` receives the point struck, in the screen's own pixels, for the hand drawn there.
export function aimPaintTarget(eye, ray, at) {
  if (!eye || !ray) return;
  const hit=panelHit(paintScreen,eye,ray,BOWL_SCREEN_REACH);
  if (hit && at) { at.x=hit.x; at.y=hit.y; }
  if (hit) return paintPadAt(hit.x,hit.y) || paintScreen;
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
