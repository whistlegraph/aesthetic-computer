import { DT, HZ, eyeHeightOf, move } from './world.mjs';
import { wheelGrade } from './monowheel.mjs';
import { bowlHeight } from './skate-bowl.mjs';
import { skateWheelSpots, skateTip, surfaceBank } from './skateboard-model.mjs';

export const hopFoot = p => [p.x, p.y - eyeHeightOf(p) + 0.035, p.z];
const skating = p => p.monowheel?.type === 'skateboard';
const speed = p => Math.hypot(p.vx, p.vz);

// Horizontal speed relative to takeoff. A small deadband keeps steady speed orange.
export const gainInk = gain => gain > 0.05 ? 0x65fa80 : gain < -0.05 ? 0xff5151 : 0xffaa42;

// A tangent frame on the actual bank. Platforms above the bowl stay level.
function contact(p, round) {
  const foot = hopFoot(p);
  const bank = round && Math.abs(foot[1] - .035 - bowlHeight(p.x, p.z, round)) < .05;
  return { foot, dx: bank ? wheelGrade(p.x, p.z, 90, round) : 0,
    dz: bank ? wheelGrade(p.x, p.z, 0, round) : 0 };
}

export function projectHop(player, input, startSpeed, tick, objects, fixed, flat, open, half) {
  const points = [];
  let body = player, airborne = !player.onGround;
  // Continue held controls, never replay a one-shot kick, flip or mount.
  const held = { ...input, bike: false, push: false, flip: false, jumpPressed: false };
  const rolling = skating(player) && !airborne;
  const round = fixed?.find(b => b.slab)?.round;
  for (let step = 1; step <= HZ; step++) {
    body = move(body, held, objects, (tick + step) * DT, fixed, flat, open, half);
    if (!body.onGround) airborne = true;
    const landed = airborne && body.onGround;
    if (step % 3 === 0 || landed) {
      const gain = speed(body) - startSpeed;
      points.push({ foot: hopFoot(body), gain, step });
      if (landed) return { points, landingGain: gain, landing: contact(body, round) };
    }
    // Half a second of carving, extending to a second if the wheels lift.
    if (rolling && !airborne && step >= HZ / 2) break;
  }
  return { points, landingGain: null };
}

// Called only with the FPS display open. Sample the actual path at 20 Hz.
// A board also travels between jumps and can leave the lip without a jump press.
export function trackMotion(last, before, player, input, tick, objects, fixed, flat, open, half) {
  const board = skating(player), lift = before.onGround && !player.onGround;
  if (last?.life !== player.life || last?.board !== board) last = null;
  if (!board && (!last || lift) && !(lift && (input.buttons & 1) && player.vy > 0)) return null;
  if (!board && last?.landed && !lift) return last;
  const round = fixed.find(b => b.slab)?.round;
  if (!last || lift || (board && last.landed)) {
    last = { life: player.life, board, steps: 0, start: speed(before),
      takeoff: lift ? contact(before, round) : null, trail: [hopFoot(before)] };
  }
  last.steps++;
  last.landed = player.onGround && !before.onGround;
  if (last.steps % 3 === 0 || last.landed) {
    last.trail.push(hopFoot(player));
    if (last.trail.length > 21) last.trail.shift();
  }
  if (board && player.onGround && !last.landed) last.start = speed(player);
  last.gain = speed(player) - last.start;
  last.round = round;
  if (last.landed) last.forecast = null;
  else if (last.steps % 4 === 1) {
    last.forecast = projectHop(player, input, last.start,
      tick, objects, fixed, flat, open, half);
    last.forecast.fromStep = last.steps;
  }
  return last;
}

// World-space strokes shared by the mesh and lens renderers.
export function motionLines(me, flight) {
  const lines = [], here = hopFoot(me);
  function line(a, b, ink) {
    if (a[0] !== b[0] || a[1] !== b[1] || a[2] !== b[2]) lines.push([...a, ...b, ink]);
  }
  function ring({ foot: [x, y, z], dx, dz }, radius, ink) {
    const point = a => {
      const u = Math.cos(a), v = Math.sin(a), h = u * dx + v * dz;
      const r = radius / Math.hypot(1, h);
      return [x + r * u, y + r * h, z + r * v];
    };
    let prev = point(0);
    for (let i = 1; i <= 20; i++) {
      const next = point(i * Math.PI / 10);
      line(prev, next, ink);
      prev = next;
    }
  }
  let from = flight.trail[0];
  for (const foot of flight.trail) {
    line(from, foot, 0x52d9ff);
    from = foot;
  }
  line(from, here, 0x52d9ff);
  if (flight.takeoff) ring(flight.takeoff, .18, 0xd0d4e0);
  from = here;
  const forecast = flight.forecast;
  for (const point of forecast.points) {
    if (forecast.fromStep + point.step <= flight.steps) continue;
    const [x, y, z] = point.foot, ink = gainInk(point.gain);
    line(from, point.foot, ink);
    // Equal time intervals make acceleration visible in the spacing.
    const dx = x - from[0], dz = z - from[2], d = Math.hypot(dx, dz);
    if (point.step % 12 === 0 && d > .001) {
      const k = .09 / d;
      line([x - dz*k, y, z + dx*k], [x + dz*k, y, z - dx*k], ink);
    }
    from = point.foot;
  }
  if (forecast.landing) {
    const { foot, dx, dz } = forecast.landing;
    const [x, y, z] = foot, ink = gainInk(forecast.landingGain);
    ring(forecast.landing, .42, ink);
    // The landing normal points away from the surface even on a steep wall.
    const k = .48 / Math.hypot(1, dx, dz);
    line(foot, [x - dx*k, y + k, z - dz*k], ink);
    // Drop a dashed vertical from the rider to the predicted landing height.
    if (!me.onGround && Math.abs(y - here[1]) > .15) {
      const dy = (y - here[1]) / 10;
      for (let i = 0; i < 10; i += 2)
        line([here[0], here[1] + dy*i, here[2]], [here[0], here[1] + dy*(i+1), here[2]], 0xd0d4e0);
    }
  }
  if (flight.board && skating(me)) {
    const ride = me.monowheel, heading = (me.yaw + (me.bikeTurn || 0)) * Math.PI / 180;
    const { dx, dz } = contact(me, flight.round);
    const slope = ride.slope || 0;
    const bank = surfaceBank(Math.tan(slope), dx * Math.cos(heading) - dz * Math.sin(heading));
    const hubs = skateWheelSpots([{}, {}, {}, {}], me.x, me.y - eyeHeightOf(me), me.z,
      heading, slope, ride, bank, me.onGround ? skateTip(ride) : 0);
    // Extend the two truck axes beyond the wheels so lean and flips stay visible.
    for (let i = 0; i < 4; i += 2) {
      const a = hubs[i], b = hubs[i+1], ink = i ? 0xff79db : 0x52d9ff;
      const end = (u, v) => [2*u.x - v.x, 2*u.y - v.y, 2*u.z - v.z];
      line(end(a, b), end(b, a), ink);
    }
    if (me.onGround) {
      const k = .7 / Math.hypot(1, dx, dz);
      line(here, [me.x - dx*k, here[1] + k, me.z - dz*k], 0xffffff);
    }
  }
  return lines;
}
