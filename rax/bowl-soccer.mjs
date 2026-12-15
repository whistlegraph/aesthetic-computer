// The server owns the hatch and the one ball. Each ball sample includes
// its position so a late arrival, a second camera and a tape see the same play.
import { BALL, createBowlBall } from './ball.mjs';
import { flagstones } from './flagstones.mjs';
import { CFG, DT, STAGE_HALF, SCHEME_LEAD } from './world.mjs';

import { bowlHeight, BOWL_COURT } from './skate-bowl.mjs';

// West wall. Project the actual grout onto a near-vertical plane on the lower bank.
// Local x runs downhill, y points into the court and z runs along the wall.
function wallStone() {
  let center, edge;
  const site = {u:-13.04, v:0, spacing:1.8};
  const socket = {...site, capture(point,rim) { center = point; edge = rim; }};
  flagstones(STAGE_HALF,(x,z)=>bowlHeight(x,z,STAGE_HALF),{court:BOWL_COURT,socket,onlyCell:socket});
  const [bankX,y,z] = center;
  // Bring the face forward so the rising bank clears the lower rim.
  const x = bankX + .28;
  const angle = 78*Math.PI/180, c = Math.cos(angle), s = Math.sin(angle);
  const corners = edge.map(([a,b,d])=>[(a-bankX)*c-(b-y)*s,d-z]);
  return Object.freeze({...site,x,y,z,c,s,corners,edge});
}
export const SERVE = wallStone();
export const GOAL = SERVE;
const {x,y,z,c,s,corners} = SERVE;
export const wallPoint = (u,d,v) => [x+c*u+s*d,y-s*u+c*d,z+v];
export function insideSocket(u,v,margin = 0) {
  return corners.every(([a,b],i) => {
    const [m,n] = corners[(i+1)%corners.length];
    return (u-a)*(n-b) - (v-b)*(m-a) >= margin*Math.hypot(m-a,n-b);
  });
}
export const atServe = p => p?.alive && Math.hypot(p.x-x,p.z-z)<3.2 &&
  Math.abs(p.y-CFG.eyeHeight-bowlHeight(p.x,p.z,STAGE_HALF))<1;

const ease = t => t*t*(3 - 2*t);
const depth = -.64;
const ticks = seconds => Math.round(seconds / DT);

// Public #paintings from the AC Mime image/png board. Keep each credit
// with its code so a late join or a replay sees the room's original pick.
export const ballGallery = [
  ['qpu','@q13R608tx'], ['nrh','@Maelyn'], ['283','@wumbus'],
  ['bxb','@q13R608tx'], ['3sf','@m005e'], ['ugv','@jeffrey'],
].map(([code,artist])=>({code,artist}));

export function createBowlSoccer(match) {
  let painting = Math.floor(Math.random()*ballGallery.length);
  const physics = createBowlBall(match);
  const { ball } = physics;
  const park = () => Object.assign(ball, { x:x+s*depth, y:y+c*depth, z, vx: 0, vy: 0, vz: 0 });
  park();
  let phase = 'ready', age = 0, opening = 0, cue, entry, cleared = false;
  let startedAt = 0;
  let lastTouch = null, winner = null;
  const change = next => { phase = next; age = 0; };
  return {
    ball,
    get kicked() { return cue === 'kick'; },
    get panels() { return { phase, serve:opening, goal:opening,
      ...(phase !== 'ready' && {scheme:'soccer', winner, startedAt, painting:ballGallery[painting],
        ...(phase === 'scored' || phase === 'close' || phase === 'drop' ? {endedAt:entry.tick} : {})}),
      ...(cue && {cue}) }; },
    open(p) {
      if (phase !== 'ready' || !atServe(p)) return false;
      painting = (painting+1)%ballGallery.length;
      startedAt = match.tick || 0;
      change('countdown');
      return true;
    },
    step() {
      cue = null;
      if (phase === 'ready') return false;
      age++;
      if (phase === 'countdown') {
        if (age >= SCHEME_LEAD - ticks(.4)) change('open');
      } else if (phase === 'open') {
        if (age === 1) cue = 'open';
        opening = ease(age / ticks(.4));
        if (opening === 1) { change('pop'); cue = 'pop'; }
      } else if (phase === 'pop') {
        const d = depth + 9 * age * DT;
        ball.x = x+s*d;
        ball.y = y+c*d;
        if (d >= BALL.r) {
          Object.assign(ball, { vy: 4, vx: 8, vz: 0 });
          change('play');
        }
      } else if (phase === 'play') {
        const moving = physics.step();
        if (physics.kicked) {
          lastTouch = physics.kicker ?? null;
          cue = 'kick';
        }
        // The launch must leave the stone before a return can score.
        const distance = (ball.x-x)*s + (ball.y-y)*c;
        const downhill = (ball.x-x)*c - (ball.y-y)*s;
        if (distance > 1.5) cleared = true;
        if (cleared && distance <= BALL.r+.06 && distance >= -BALL.r &&
            insideSocket(downhill,ball.z-z,BALL.r)) {
          entry = { tick:match.tick, x: ball.x, y: ball.y, z: ball.z };
          Object.assign(ball, {vx:0, vy:0, vz:0});
          winner = lastTouch;
          change('drop');
          cue = 'net';
        }
        return moving || phase === 'drop';
      } else if (phase === 'drop') {
        const t = age / ticks(.32);
        ball.x = entry.x + (x+s*depth - entry.x) * ease(t);
        ball.z = entry.z + (z - entry.z) * ease(t);
        ball.y = entry.y + (y+c*depth - entry.y) * ease(t);
        if (t === 1) change('close');
      } else if (phase === 'close') {
        opening = 1 - ease(age / ticks(.3));
        if (!opening) { change('scored'); cue = 'goal'; }
      } else if (phase === 'scored' && age >= ticks(winner === null ? .55 : 2.4)) {
        lastTouch = winner = null;
        cleared = false;
        park();
        entry = null;
        change('ready');
      }
      return true;
    },
  };
}
