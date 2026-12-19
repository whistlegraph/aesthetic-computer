// 🎐 A bell on the bowl's rail taken in hand (2026-12-19, @jeffrey: "they
// can grab on and then wiggle it and physically ring the bell … a graspable
// object one cant move position from / until they 'let go' … so they can
// pull it etc with movement … this way it can be collaborative"). The room
// puts a hand on the nearest bell's cord at a press of use (match.mjs); from
// then the body stands where it is, and the way it leans on the stick and
// turns its look is how far the cord is drawn along the rail, `pull` from -1
// to 1. Every screen swings its own clapper to that (pool-view.mjs), so the
// cup is struck and heard by all. Use again, a jump or a duck lets go.
import { WALK } from './bowl-walk.mjs';

// Five furin, one note of the room's pentatonic scale on each. A bracket
// grows from a post and reaches .45 m along the rail to the pivot.
export const CHIME = { arm: .45, rise: 1.14, lip: .4, posts: [5,18,31,44,56], notes: ['G','A','B','D','E'] };
function mount(post, step) {
  const yaw = post*Math.PI/32, dx = Math.cos(yaw), dz = -Math.sin(yaw);
  const x = -dz*WALK.railAt+dx*CHIME.arm, z = dx*WALK.railAt+dz*CHIME.arm;
  return {x, y:WALK.y+WALK.rail+CHIME.rise, z, yaw, dx, dz, step, size:1.08-.04*step};
}
export const chimeMounts = () => CHIME.posts.map(mount);
const MOUNTS = chimeMounts();

// The cord is held this far down from the pin; a hand reaches it from this near.
export const BELL_GRIP = { hold: .62, reach: 1.3, tall: 1.1, swing: .62, ease: .3 };
export const bellHand = (b, sail = b.sail || 0) => {
  const L = BELL_GRIP.hold*b.size, s = Math.sin(sail)*L;
  return [b.x+b.dx*s, b.y-Math.cos(sail)*L, b.z+b.dz*s];
};
// The nearest bell a standing body can reach, or -1.
export function bellNear(p) {
  let best = -1, near = BELL_GRIP.reach;
  for (const [n,b] of MOUNTS.entries()) {
    const d = Math.hypot(p.x-b.x, p.z-b.z);
    if (d < near && Math.abs(p.y-(b.y-BELL_GRIP.hold)) < BELL_GRIP.tall) { near = d; best = n; }
  }
  return best;
}
export const canRing = p => !!p.alive && !!p.onGround && !p.bike && !p.monowheel && !p.balloon &&
  !p.swimming && !p.boat && !p.obbyGrip && !p.frozen && !p.limp && !p.skyEntry;

// One tick with a hand on the cord: the body keeps its place and its look
// goes on; `direction` is the world's own (world.mjs), handed in.
export function stepBell(player, cmd, direction) {
  const g = {...player.bell}, b = MOUNTS[g.n];
  const p = {...player, bell:g, yaw:cmd.yaw ?? player.yaw, pitch:cmd.pitch ?? player.pitch, vx:0, vz:0};
  const again = !!cmd.use && !cmd.repeatUse && g.age > 0;
  if (!b || !canRing(p) || again || cmd.rag || cmd.bike || cmd.drop || ((cmd.buttons || 0) & 3)) {
    delete p.bell;
    return p;
  }
  g.age = Math.min(2, (g.age || 0)+1);
  const f = direction(p.yaw), r = direction(p.yaw-90), fwd = cmd.fwd || 0, right = cmd.right || 0;
  const along = (f.x*fwd+r.x*right)*b.dx + (f.z*fwd+r.z*right)*b.dz + 1.2*(f.x*b.dx+f.z*b.dz);
  const target = Math.max(-1, Math.min(1, along));
  g.pull = Math.round((g.pull+(target-g.pull)*BELL_GRIP.ease)*100)/100;
  return p;
}
