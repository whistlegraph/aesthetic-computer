// The server owns both hatches and the one ball. Each ball sample includes
// their positions so a late arrival, a second camera and a tape see the same play.
import { BALL, createBowlBall } from './ball.mjs';
import { CFG, DT } from './world.mjs';

export const SERVE = Object.freeze({ x: 3, z: 2, r: .96 });
export const GOAL = Object.freeze({ x: -4.4, z: 2, r: 1.23 });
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
  let phase = 'ready', age = 0, serve = 0, goal = 1, cue, entry, first = true;
  const change = next => { phase = next; age = 0; };
  return {
    ball,
    get kicked() { return cue === 'kick'; },
    get panels() { return { phase, serve, goal, ...(cue && {cue}) }; },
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
        serve = ease(age / ticks(.4));
        if (serve === 1) { change('pop'); cue = 'pop'; }
      } else if (phase === 'pop') {
        ball.y = depth + 9 * age * DT;
        if (ball.y >= BALL.r) {
          Object.assign(ball, { vy: 6.4, vx: -1.45, vz: 1.2 });
          change('play');
        }
      } else if (phase === 'play') {
        const moving = physics.step();
        if (physics.kicked) cue = 'kick';
        const previous = serve;
        serve = 1 - ease(Math.min(1, age / ticks(.4)));
        if (!first) goal = 1 - serve;
        // Only catch a low ball whose whole footprint clears the lip.
        // A lob or a ball floating over the opening stays in play.
        if (goal === 1 && ball.y <= BALL.r + .09 &&
            Math.hypot(ball.x - GOAL.x, ball.z - GOAL.z) <= GOAL.r - BALL.r) {
          entry = { x: ball.x, y: ball.y, z: ball.z };
          Object.assign(ball, {vx:0, vy:0, vz:0});
          change('drop');
          cue = 'net';
        }
        return moving || previous !== serve || phase === 'drop';
      } else if (phase === 'drop') {
        const t = age / ticks(.32);
        ball.x = entry.x + (GOAL.x - entry.x) * ease(t);
        ball.z = entry.z + (GOAL.z - entry.z) * ease(t);
        ball.y = entry.y + (depth - entry.y) * t*t;
        if (t === 1) change('close');
      } else if (phase === 'close') {
        goal = 1 - ease(age / ticks(.3));
        if (!goal) { change('scored'); cue = 'goal'; }
      } else if (phase === 'scored' && age >= ticks(.55)) {
        first = false;
        park();
        change('open');
      }
      return true;
    },
  };
}
