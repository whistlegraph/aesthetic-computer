import { BALL, KICK_REACH, bowlStep, kickBall } from './ball.mjs';
import { heldControls } from './hop-preview.mjs';
import { CFG, DT, HZ, move } from './world.mjs';

const point = b => [b.x, b.y, b.z];
const speed = b => Math.hypot(b.vx, b.vz);
const approach = .4;

// Cache only debug copies. Reuse a predicted step when the real runner
// reaches it with the same controls. Refresh the surroundings every four
// ticks, as for a hop, and discard the path immediately on a correction.
export function trackStride(last, stride) {
  const {player, tick, input} = stride;
  const next = last?.steps[0];
  const reuse = next && tick === last.tick+1 && tick % 4 &&
    ['x','y','z','vx','vy','vz','life','bike','raxball'].every(k=>player[k]===next[k]) &&
    ['fwd','right','yaw','pitch','buttons','freeWalk'].every(k=>input[k]===last.input[k]);
  return {...stride, input:heldControls(input), steps:reuse ? last.steps.slice(1) : []};
}

// Continue the local stride up to the first touch, then let the ball fly.
// These copies never enter playback, the room, or the sound and scoring paths.
function projectBall(pose, stride, quietUntil) {
  const ball = { ...pose.position }, wash = (pose.source.wash || 0) + pose.age;
  const points = [];
  let body = stride?.player;
  // A stationary pair on the flat has no closing speed.
  if (body?.onGround && !body.bike && body.y === CFG.eyeHeight && !speed(body) &&
      !stride.input.fwd && !stride.input.right && !stride.input.buttons &&
      ball.y === BALL.r && !ball.vy && !speed(ball)) body = null;
  for (let step = 1; step <= HZ; step++) {
    bowlStep(ball, wash + step*DT);
    let kick = false;
    if (body && step <= approach*HZ) {
      const {tick, objects, fixed, flat, open, half, seaSeconds, steps, input} = stride;
      body = steps[step-1] ??= move(body, input, objects, (tick+step)*DT,
        fixed, flat, open, half, undefined, undefined, seaSeconds + step*DT);
      if (pose.at + step*DT*1000 >= quietUntil && kickBall(ball, body, 0, 0, true)) {
        kick = true;
        body = null;
      }
    }
    if (kick || step % 3 === 0) points.push({ step, center:point(ball), kick });
  }
  return points;
}

// The trail records the actual picture, including any network corrections.
// Keep it on the simulation clock so slowing the game also slows the overlay.
export function trackBall(last, packet, playback, stride) {
  const pose = playback.last;
  if (!pose || packet?.panels?.scheme !== 'soccer' || packet.panels.phase !== 'play') return null;
  const {at} = pose, {startedAt} = packet.panels;
  const here = point(pose.position), pending = !!playback.pending;
  const trail = last && last.startedAt === startedAt && at >= last.at && at-last.at < 180 ? last.trail : [];
  while (trail.length && at-trail[0].at > 1000) trail.shift();
  if (!trail.length || at-trail.at(-1).at >= 50 - 1e-6) trail.push({ at, center:here });
  const body = stride?.player, ball = pose.position;
  const near = body && body.raxball !== false && playback.canPreview(packet,at) && pose.age <= .25 &&
    Math.hypot(ball.x-body.x,ball.z-body.z) <= KICK_REACH + approach * (speed(ball) + Math.max(CFG.runSpeed,speed(body)));
  const forecast = playback.missedAt != null ? [] : projectBall(pose, near ? stride : null, playback.quietUntil);
  const reach = near && !speed(ball) && !ball.vy && !forecast.some(p=>p.kick);
  return { at, startedAt, here, trail, forecast, pending, reach, server:point(packet) };
}

export function ballLines({ here, trail, forecast, pending, reach, server }) {
  const lines = [];
  function line(a, b, ink) {
    if (a[0] !== b[0] || a[1] !== b[1] || a[2] !== b[2]) lines.push([...a, ...b, ink]);
  }
  function ring([x,y,z], vertical, ink, radius=BALL.r, dashed=false) {
    let prev = [x+radius, y, z];
    const count = dashed ? 32 : 16;
    for (let i = 1; i <= count; i++) {
      const a = i*Math.PI*2/count, r = radius*Math.sin(a);
      const next = [x+radius*Math.cos(a), vertical ? y+r : y, vertical ? z : z+r];
      if (!dashed || i%2) line(prev, next, ink);
      prev = next;
    }
  }
  let from = trail[0].center;
  for (const p of trail) {
    line(from, p.center, 0x52d9ff);
    from = p.center;
  }
  line(from, here, 0x52d9ff);
  if (reach) ring(here, false, 0xd0d4e0, KICK_REACH, true);
  from = here;
  let ink = pending ? 0xffaa42 : 0x65fa80;
  for (const {step, center, kick} of forecast) {
    line(from, center, ink);
    if (kick) {
      ink = 0xffaa42;
      ring(center, false, ink, KICK_REACH);
    }
    // Crossbars every fifth of a second, as on the hop and skating paths.
    const [x,y,z] = center, dx = x-from[0], dz = z-from[2], d = Math.hypot(dx,dz);
    if (step % 12 === 0 && d > .001) {
      const k = .14/d;
      line([x-dz*k, y, z+dx*k], [x+dz*k, y, z-dx*k], ink);
    }
    from = center;
  }
  // Mark the latest packet itself, before any extrapolation or smoothing.
  if (Math.hypot(...server.map((v,i) => v-here[i])) > BALL.r/2) {
    ring(server, false, 0xff79db);
    ring(server, true, 0xff79db);
  }
  return lines;
}
