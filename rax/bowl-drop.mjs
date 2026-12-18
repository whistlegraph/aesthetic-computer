// A sparse sample of the same texels that the surface shader is about to
// deposit. Their positions stay on the ship as the player turns or moves.
import { PAINT_SIZE, PAINT_TILE, PAINT_PAD, PAINT_HALF, BOWL_SIZE, BOWL_SPAN, keyOf } from './bowl-paint.mjs';
import { WALK } from './bowl-walk.mjs';
import { bowlHeight } from './skate-bowl.mjs';
import { groundScale } from './bowl-surface.mjs';

export function inkGrain(x, y) {
  const a = Math.imul(x, 73856093) ^ Math.imul(y, 19349663);
  const b = Math.imul(a ^ (a >>> 15), 2246822507);
  return ((b ^ (b >>> 13)) & 65535) / 65535;
}

// The coping lands first, then the bank, then the court under your feet.
// Match inkGrain and the per-pixel clock in bowlInkShader.
export function inkImpact(x, z, y, seed, cluster, landingX, landingZ) {
  const reach = Math.min(1, Math.hypot(x-landingX,z-landingZ) / (WALK.outer+Math.hypot(landingX,landingZ)));
  return .842 - .645*reach - .084*y/WALK.y + .15*(seed-.5) + .055*(cluster-.5);
}

let grains;
function sampleGrains() {
  const points = [], pitch = BOWL_SPAN/BOWL_SIZE, step = 22;
  for (let row = 0; row < BOWL_SIZE; row += step) for (let col = 0; col < BOWL_SIZE; col += step) {
    const cx = col + Math.floor(inkGrain(col+7,row)*step);
    const cy = row + Math.floor(inkGrain(col,row+11)*step);
    const ix = cx - PAINT_PAD, iy = cy - PAINT_PAD;
    const mx = (ix+.5-PAINT_SIZE/2)*pitch, mz = (iy+.5-PAINT_SIZE/2)*pitch;
    const inv = groundScale(Math.hypot(mx,mz)), x = mx*inv, z = mz*inv;
    const radius = Math.hypot(x,z);
    if (radius > WALK.outer) continue;
    const y = radius > PAINT_HALF ? WALK.y : bowlHeight(x,z,PAINT_HALF);
    const k = ((iy & (PAINT_TILE-1))*PAINT_TILE + (ix & (PAINT_TILE-1)))*4;
    points.push({x,y,z,id:keyOf(ix,iy),k,seed:inkGrain(cx,cy),cluster:inkGrain(cx>>3,cy>>3)});
  }
  return points;
}

// A tapered vertical streak ends exactly when its pixel hits the stone.
// Depth testing hides the far side of the bank. No particle simulation,
// random frame seeds or brush events are involved.
export function fallingInk(paint, drop, eye, tri) {
  if (!paint?.tiles.size || drop.progress <= 0 || drop.progress >= 1) return;
  grains ??= sampleGrains();
  for (const {x,y,z,id,k,seed,cluster} of grains) {
    const t = (inkImpact(x,z,y,seed,cluster,drop.x,drop.z) - drop.progress) / .13;
    if (t <= 0 || t >= 1) continue;
    const b = paint.tiles.get(id)?.bytes;
    if (!b?.[k+3]) continue;
    const h = y + t*(2-t)*(1.7 + 2.8*seed);
    const dx = x-eye.x, dz = z-eye.z, r = Math.hypot(dx,dz);
    if (r < .1 || h >= eye.y) continue;
    const size = (.0024+.0019*seed)*Math.hypot(r,eye.y-h)*Math.min(1,b[k+3]/72,(1-t)*4,drop.progress*25);
    const u = size*dz/r, v = -size*dx/r;
    const tail = (.48+1.28*cluster)*(1-t)*Math.min(1,t*6);
    const ink = (b[k]<<16) | (b[k+1]<<8) | b[k+2];
    const hot = seed > .86 ? 0xfffaca : cluster < .5 ? 0x78faff : 0xff68bb;
    tri([x-u,h,z-v], [x+u,h,z+v], [x,h+tail,z], [hot,hot,ink]);
  }
}
