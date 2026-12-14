// The server owns the hatch and the one ball. Each ball sample includes
// its position so a late arrival, a second camera and a tape see the same play.
import { BALL, createBowlBall } from './ball.mjs';
import { flagstones } from './flagstones.mjs';
import { CFG, DT } from './world.mjs';

// Reuse the court generator on a small flat patch, once on each peer.
const site = { x:3, z:2, spacing:2.25 };
let corners;
const socket = {...site, capture:poly => corners = poly};
flagstones(9, () => 0, {socket, onlyCell:socket});
export const SERVE = Object.freeze({ ...site, corners });
export const GOAL = SERVE;
export function insideSocket(x,z,margin = 0) {
  return corners.every(([a,b],i) => {
    const [c,d] = corners[(i+1)%corners.length];
    return (x-a)*(d-b) - (z-b)*(c-a) >= margin*Math.hypot(c-a,d-b);
  });
}
export const atServe = p => p?.alive && Math.abs(p.y - CFG.eyeHeight) < 1 &&
  Math.hypot(p.x - SERVE.x, p.z - SERVE.z) < 2.2;

const ease = t => t*t*(3 - 2*t);
const depth = -.64;
const ticks = seconds => Math.round(seconds / DT);

export function createBowlSoccer(match) {
  const physics = createBowlBall(match);
  const { ball } = physics;
  const park = () => Object.assign(ball, { x: SERVE.x, y: depth, z: SERVE.z, vx: 0, vy: 0, vz: 0 });
  park();
  let phase = 'ready', age = 0, opening = 0, cue, entry, cleared = false;
  const change = next => { phase = next; age = 0; };
  return {
    ball,
    get kicked() { return cue === 'kick'; },
    get panels() { return { phase, serve:opening, goal:opening, ...(cue && {cue}) }; },
    open(p) {
      if (phase !== 'ready' || !atServe(p)) return false;
      change('open');
      return true;
    },
    step() {
      cue = null;
      if (phase === 'ready') return false;
      age++;
      if (phase === 'open') {
        if (age === 1) cue = 'open';
        opening = ease(age / ticks(.4));
        if (opening === 1) { change('pop'); cue = 'pop'; }
      } else if (phase === 'pop') {
        ball.y = depth + 9 * age * DT;
        if (ball.y >= BALL.r) {
          Object.assign(ball, { vy: 7.2, vx: -4.8, vz: -1.8 });
          change('play');
        }
      } else if (phase === 'play') {
        const moving = physics.step();
        if (physics.kicked) cue = 'kick';
        // The launch must leave the stone before a return can score.
        if (!insideSocket(ball.x,ball.z,-BALL.r)) cleared = true;
        if (cleared && ball.y <= BALL.r + .09 && ball.vy <= 1 &&
            insideSocket(ball.x,ball.z,BALL.r + .04)) {
          entry = { x: ball.x, y: ball.y, z: ball.z };
          Object.assign(ball, {vx:0, vy:0, vz:0});
          change('drop');
          cue = 'net';
        }
        return moving || phase === 'drop';
      } else if (phase === 'drop') {
        const t = age / ticks(.32);
        ball.x = entry.x + (GOAL.x - entry.x) * ease(t);
        ball.z = entry.z + (GOAL.z - entry.z) * ease(t);
        ball.y = entry.y + (depth - entry.y) * t*t;
        if (t === 1) change('close');
      } else if (phase === 'close') {
        opening = 1 - ease(age / ticks(.3));
        if (!opening) { change('scored'); cue = 'goal'; }
      } else if (phase === 'scored' && age >= ticks(.55)) {
        cleared = false;
        park();
        change('open');
      }
      return true;
    },
  };
}
