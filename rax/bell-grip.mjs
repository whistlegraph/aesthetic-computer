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
// (🎐 Two groups at opposite ends of the bowl, one past each end of the floor piano, with plain walkway between (2026-12-20, @jeffrey: "the hand bells can be separated out a bit more and away from the piano / on opposite ends of bowl! / that frames the piano nicely and still gives some normal walkway area"). Within a group they are a step and a half apart, still near enough for a few to play together. They were five side by side on the beam, across from the piano.)
export const CHIME = { fan: Math.PI/5, arm: .45, rise: 1.14, lip: .4, posts: [2.4,3.4,4.4,28.1,29.1],
  notes: ['G','A','B','D','E'] };
function mount(post, step) {
  const yaw = post*Math.PI/32, tx = Math.cos(yaw), tz = -Math.sin(yaw);
  const x = -tz*WALK.railAt+tx*CHIME.arm, z = tx*WALK.railAt+tz*CHIME.arm;
  // (Side by side they would all swing one way and a wind along the rail would leave them still: each is hung turned a fifth of a half turn from the next, so any wind crosses some of them, and each is drawn its own way by a hand.)
  const swing = yaw+(step-2)*CHIME.fan+CHIME.fan*.42, dx = Math.cos(swing), dz = -Math.sin(swing);
  return {x, y:WALK.y+WALK.rail+CHIME.rise, z, yaw, swing, tx, tz, dx, dz, step, size:1.08-.04*step};
}
export const chimeMounts = () => CHIME.posts.map(mount);
const MOUNTS = chimeMounts();

// 🎹 A piano in the walkway's floor (2026-12-19, @jeffrey: "line the whole perimeter with musical pads"). The walkway is 56 slices of glass all the way round. The piano is the half of them across the bowl from the bells, two octaves as Notepat has them (2026-12-20, @jeffrey: "can the bells be organized away from midi floor piano and can midi floor piano be only two octaves like notepat"; it was four octaves and went the whole way round, under the bells too). From C4 across the bowl it rises each way round to C6, so either way round is the same scale ("it would be like symmetrical"). White keys alone, 29 of them ("perhaps we shouldnt include semitones either for now"). A foot put on a key sounds it for as long as it stands there; the glass by the bells is still.
export const PAD = { count: 56, span: 14, low: 60, at: Math.PI/2, r: (WALK.inner+WALK.railAt)/2 };
PAD.turn = 2*Math.PI/PAD.count;
const WHITE = [0,2,4,5,7,9,11];
// How many slices a slice is from the lowest key, which lies across the bowl from the bells; a slice further than `span` is no key.
export const padReach = k => PAD.count/2-Math.abs(k-PAD.count/2);
export const padKey = k => padReach(k) <= PAD.span;
// The note at a place (MIDI): highest at the two ends of the piano.
export const padMidi = k => { const d = Math.min(padReach(k),PAD.span); return PAD.low+12*Math.floor(d/7)+WHITE[d%7]; };
export const padMounts = () => Array.from({length:PAD.count}, (_,k) => {
  const yaw = PAD.at+(k-PAD.count/2)*PAD.turn;
  // (`step`: the key as the piano counts it, 0 for A0: walkway-piano.mjs.)
  return {k, yaw, x:Math.sin(yaw)*PAD.r, y:WALK.y+.012, z:Math.cos(yaw)*PAD.r, step:padMidi(k)-21, key:padKey(k), lit:-Infinity, held:0};
});
// 🎛️ What the piano is voiced as, chosen for the room on a panel on the rail beside the bells (2026-12-19, @jeffrey: "a panel on the side by radio that can pick the midi voice").
// It is a General MIDI program, 0 to 127, typed on a number pad there (pieces/midi-pad.mjs). The six names are what a room kept before the pad.
const OLD_VOICES = { piano:0, organ:19, marimba:12, strings:48, square:80, bells:14 };
export const pianoProgram = v => Number.isInteger(v) && v >= 0 && v <= 127 ? v : OLD_VOICES[v] ?? 0;
const panelYaw = 13.55*Math.PI/32;
export const VOICE_PANEL = Object.freeze({ x:Math.sin(panelYaw)*(WALK.railAt-.12), y:WALK.y+WALK.rail+.49, z:Math.cos(panelYaw)*(WALK.railAt-.12),
  yaw:panelYaw*180/Math.PI, pitch:0, w:.5, h:.75, cols:64, rows:96 });
// Which key a standing body's feet are on, or -1. A key is its whole slice of the walkway, from the bowl's lip to the rail, with no gap between it and the next (2026-12-19, @jeffrey: "can the hit area be the whole strip"); it was the drawn tile alone.
export function padUnder(p) {
  if (p.onGround === false || !(p.y-WALK.y > .7 && p.y-WALK.y < 2.4)) return -1;
  const r = Math.hypot(p.x,p.z);
  if (r < WALK.inner || r > WALK.outer) return -1;
  const k = Math.round((Math.atan2(p.x,p.z)-PAD.at)/PAD.turn+PAD.count/2);
  const slice = ((k%PAD.count)+PAD.count)%PAD.count;
  return padKey(slice) ? slice : -1;
}
// The cord is held this far down from the pin; a hand reaches it from this near.

export const BELL_GRIP = { hold: .62, reach: 1.3, tall: 1.1, swing: .7, ease: .5, high: 22 };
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
  // 🎹 The look picks the octave: up for the one above, down for the one below.
  g.oct = p.pitch > BELL_GRIP.high ? 1 : p.pitch < -BELL_GRIP.high ? -1 : 0;
  return p;
}
