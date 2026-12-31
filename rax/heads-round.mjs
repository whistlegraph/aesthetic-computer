// One press rolls one shared bill. Only the room samples randomness. Spectators
// and returning players read the same moving reels from the simulation tick.
import { HZ, SCHEME_LEAD } from './world.mjs';
import { HEADS_BUTTON, FLOWER_BUTTON } from './bank-stone.mjs';
import { RACK, ROCKET_BUTTON, rocketDoorTick } from './raxette.mjs';
import { OBBY_BUTTON } from './obby.mjs';
import { SERVE } from './bowl-soccer.mjs';

export const HATCHES = [HEADS_BUTTON, OBBY_BUTTON, RACK, FLOWER_BUTTON, ROCKET_BUTTON, SERVE];
export const HATCH_OPEN_TICKS = Math.round(HZ*.41);
export function rocketDoorCue(before,now) {
  if (!before || now.duel?.kind!=='rocket' || now.duel.result) return;
  const start=rocketDoorTick(now.items);
  if (start==null || now.tick<start || now.tick>=start+HATCH_OPEN_TICKS+.34*HZ) return;
  if (rocketDoorTick(before.items)!==start) return now.tick-start<.34*HZ ? 'open' : undefined;
  if (before.tick<start+HATCH_OPEN_TICKS && now.tick>=start+HATCH_OPEN_TICKS) return 'pop';
}
export const REEL_STOPS = [.85, 1.45, 2.05].map(t => Math.round(t * HZ));
const faces = ['head','gnat','kite','head','bell','anvil'];
export function spinHeads(start, random) {
  return {start, lineup:REEL_STOPS.map(() => faces[Math.min(faces.length-1, Math.floor(random()*faces.length))])};
}

export function reelAt(round, tick, i, reduced = false) {
  const stop = REEL_STOPS[i], left = Math.max(0, stop - Math.max(0,tick-round.start));
  const landed = left === 0;
  const travel = left/HZ * (4 + 5*left/stop);
  const steps = Math.ceil(travel);
  const kind = round.lineup[i];
  if (landed || reduced) return {kind, landed, offset:0};
  const n = faces.indexOf(kind) + steps;
  return {kind:faces[n%faces.length], next:faces[(n-1)%faces.length], landed, offset:steps-travel};
}

// Slide out of the actual recess, ease past the stop, settle at hand height.
export function hatchPoint(slot, t = 1) {
  const {x,y,z} = HATCHES[slot], radius = Math.hypot(x,z);
  const lift = Math.max(0, Math.min(1, (t-.14)/.86)) - 1;
  const out = 1 + lift * lift * (2.35 * lift + 1.35);
  const scale = 1 - (1.56*out - .48)/radius;
  return {x:x*scale, y:y-.17 + .16*Math.sin(out*Math.PI), z:z*scale};
}
export const HATCH_HOMES = HATCHES.map((_,i) => hatchPoint(i));

export function approachHatch(seat) {
  const {x,z} = HATCH_HOMES[0];
  // Two staggered arcs leave room for all sixteen players to face the gun.
  const inner = seat < 7, index = inner ? seat : seat-7;
  const offset = Math.ceil(index/2) * (index%2 ? 1 : -1);
  const angle = Math.atan2(x,z) + offset * (inner ? .46 : .32);
  const reach = inner ? 1.9 : 2.85;
  const px = x-reach*Math.sin(angle), pz = z-reach*Math.cos(angle);
  return {x:px,z:pz,yaw:Math.atan2(x-px,z-pz)*180/Math.PI,pitch:-5};
}

// Each line has one second in sounds/heads-voice.mp3.
export const HEAD_CALLS = ["Let's spin!", "Grab a gun!", 'Heads up!', 'Nice shot!', 'Yippee!', 'Again?'];
export function headsCues(before,now,armed) {
  const round=now.headsRound;
  if (!round) return;
  const same=before?.headsRound?.start===round.start;
  const dt=now.tick-round.start, last=same ? before.tick-round.start : -1;
  // Never recite missed calls on a late join, backup packet or resume.
  if (dt<=last || (!same && dt>.34*HZ)) return;
  if (round.result) {
    if (same && !before.headsRound.result && now.tick-round.ended<HZ*.45)
      return {line:round.result==='won' ? 4 : 5};
    return;
  }
  const crossed=t=>last<t && dt>=t && dt-t<.34*HZ;
  if (crossed(0)) return {line:0};
  if (crossed(Math.round(HZ*1.14)) && !armed) return {line:1};
  if (crossed(SCHEME_LEAD)) return {line:2};
  if (same && before.left===3 && now.left>0 && now.left<3 && dt>SCHEME_LEAD+HZ && dt-last<HZ*.45) return {line:3};
  const stop=REEL_STOPS.findIndex(crossed);
  if (stop!==-1) return {stop};
  if (dt<REEL_STOPS[2] && Math.floor(dt/6)>Math.floor(last/6)) return {click:true};
}
