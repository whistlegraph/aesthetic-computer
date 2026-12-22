import { bowlHeight } from './skate-bowl.mjs';
// Rax's ground board borrows Oskiewar's tire, twin decks, five spokes and speed-charged turbo.
// The public model proportions are in xbox/live/objects/monowheel.lisp.
export const WHEEL_BAYS = [
  { id: 'monowheel-1', x: -7, z: 2, yaw: 0 },
  { id: 'monowheel-2', x: -8.5, z: 2, yaw: 0 },
  { id: 'skateboard-1', x: -7, z: 4.2, yaw: 0 },
];
export const isMonowheel = (board) => boardType(board) === 'monowheel';
const rideId = board => {
  const id = typeof board === 'string' ? board : Array.isArray(board) ? board[0] : board?.id;
  return typeof id === 'string' ? id : undefined;
};
export const isRollerSkates = board => !!rideId(board)?.startsWith('skates-');
export const boardType = (board) => {
  const id = rideId(board);
  if (id?.startsWith('monowheel-')) return 'monowheel';
  return id?.startsWith('skateboard-') || isRollerSkates(id) ? 'skateboard' : null;
};
export const isRideBoard = (b) => !!boardType(b);
export const WHEEL_RADIUS = 0.28; // m, tire radius
const CRUISE = 9, TURBO = 40; // m/s along the surface at full throttle
const MOTOR = 32; // m/s² of tractive acceleration at full throttle
const ROLL = 1.6; // m/s² of rolling loss with the motor released
const GRAVITY = 28; // m/s², the same gravity as the airborne rider
const PUMP = 20; // J/kg of leg work per radian of bend crossed while crouched
const DECK = .5; // m between the front and back contact samples
const MOTION_SCALE = 1024; // m/s represented by full-scale pmove input

// The deck spans the contact rings. A sample past the edge sees the level coping.
export function wheelGrade(x, z, yaw, half) {
  if (!half || Math.hypot(x, z) > half) return 0;
  const angle = yaw * Math.PI / 180;
  const dx = DECK / 2 * Math.sin(angle), dz = DECK / 2 * Math.cos(angle);
  const height = (x, z) => bowlHeight(Math.min(half, Math.hypot(x, z)), 0, half);
  return (height(x + dx, z + dz) - height(x - dx, z - dz)) / DECK;
}

export function wheelDrive(p, cmd, dt, grade = 0, half = 0, feet) {
  const old = p.monowheel;
  const rad = Math.PI / 180,
    r = Math.hypot(p.x, p.z);
  const heading = p.yaw * rad;
  const alongBank = r ? (p.x * Math.sin(heading) + p.z * Math.cos(heading)) / r : 0;
  // The stick points into the picture. The observer can orbit a coasting board
  // without changing its travel direction, including while captured by a pipe.
  const fwd = cmd.fwd || 0, right = cmd.right || 0;
  const stick = Math.min(1, Math.hypot(fwd, right));
  const aim = (cmd.yaw ?? p.yaw) - Math.atan2(right, fwd) / rad;
  const error = (aim - p.yaw + 540) % 360 - 180;
  const along = stick * Math.cos(error * rad);
  const cross = stick * Math.sin(error * rad);
  let pipe = old.pipe,
    escape = Math.max(0, (old.escape || 0) - dt);
  if (cmd.duck && !p.onGround && !old.crouched) {
    pipe = null;
    escape = 0.9;
  }
  if (!half || r > half + 0.1) pipe = null;
  const groundSpeed = Math.hypot(p.vx || 0, p.vz || 0);
  if (!pipe && half && !escape && p.onGround && groundSpeed > 2.8 &&
      r >= half * .73 && r < half * .95 && Math.abs(alongBank) > .75 && Math.abs(cross) < .35) {
    const yaw = Math.round(p.yaw / 45) * 45;
    pipe = { yaw, lane: p.x * Math.cos(yaw * rad) - p.z * Math.sin(yaw * rad) };
  }
  const speed = old.speed || 0;
  // Hold 7 m/s along the surface for .9 s to charge. Below 3 m/s on contact it resets.
  const charge = p.onGround && Math.abs(speed) < 3 ? 0
    : Math.min(1, (old.charge || 0) + (Math.abs(speed) > 7 ? dt / .9 : 0));
  const turbo = charge >= 1;
  const h = half && r <= half ? bowlHeight(p.x, p.z, half) : 0;
  const contact = p.onGround && half && r <= half && (feet === undefined || Math.abs(feet - h) < .05);
  if (half && !contact) grade = 0;
  const throttle = pipe ? along : stick;
  const coasting = Math.abs(throttle) <= .01;
  let nextSpeed = speed, deficit = 0;
  if (p.onGround) {
    // Pay for the height actually reached by the last move. At rest the
    // downhill component starts the return even at the top of a stalled run.
    const tracked = contact && old.h !== undefined && old.x !== undefined;
    if (tracked) {
      const rise = h - old.h;
      const travel = Math.hypot(p.x - old.x, p.z - old.z, rise);
      // Legs load the concave transition in either direction. Over the convex
      // coping the tire unloads. Turning without traveling does no work.
      let bend = 0;
      if (cmd.duck && travel) {
        const along = (p.x - old.x) * Math.sin(heading) + (p.z - old.z) * Math.cos(heading);
        const before = wheelGrade(old.x, old.z, p.yaw, half);
        bend = Math.max(0, Math.sign(along) * (Math.atan(grade) - Math.atan(before)));
      }
      const work = PUMP * bend - GRAVITY * rise - (old.coasting ? ROLL * travel : 0);
      const kinetic = .5 * speed * speed + work - (old.deficit || 0);
      // pmove can coast a fraction past the turning point. Pay back that
      // excess height on the way down before the wheel regains speed.
      if (coasting && grade) deficit = Math.max(0, -kinetic);
      nextSpeed = Math.sign(old.reverse ? -speed : speed || -grade) * Math.sqrt(2 * Math.max(0, kinetic));
    } else if (!contact) {
      nextSpeed -= GRAVITY * grade / Math.hypot(1, grade) * dt;
    }
    if (!coasting) {
      const sign = Math.sign(throttle), target = Math.abs(throttle) * (turbo ? TURBO : CRUISE);
      nextSpeed += sign * Math.min(MOTOR * Math.abs(throttle) * dt, Math.max(0, target - sign * nextSpeed));
    } else if (!contact) {
      nextSpeed -= Math.sign(nextSpeed) * Math.min(Math.abs(nextSpeed), ROLL * dt);
    }
  }
  // A stopped wheel needs a displacement before there is a height to trade.
  const pull = GRAVITY * grade / Math.hypot(1, grade);
  let travelSpeed = nextSpeed, reverse = false;
  if (contact && coasting) {
    reverse = nextSpeed * pull > 0 && Math.abs(nextSpeed) <= (Math.abs(pull) + ROLL) * dt;
    const mid = nextSpeed - pull * dt / 2;
    travelSpeed = Math.sign(mid) * Math.max(0, Math.abs(mid) - ROLL * dt / 2);
  }
  const maxTurn = (p.onGround ? 260 : 90) * dt;
  const turn = pipe || !stick ? 0 : Math.max(-maxTurn, Math.min(maxTurn, error * (1 - Math.exp(-7 * dt)))) * stick;
  const leanTarget = -turn / maxTurn;
  const lean = (old.lean || 0) + (leanTarget - (old.lean || 0)) * (1 - Math.exp(-10 * dt));
  const yaw = pipe ? pipe.yaw : (p.yaw + turn + 360) % 360;
  return {
    state: {
      type: old.type || 'monowheel',
      ...(pipe ? { pipe } : {}),
      ...(escape ? { escape } : {}),
      ...(cmd.duck ? { crouched: true } : {}),
      ...(pipe && along * speed < -1.5 ? { braking:true } : {}),
      ...(contact ? { h, x: p.x, z: p.z, coasting } : {}),
      ...(reverse ? { reverse } : {}),
      ...(deficit ? { deficit } : {}),
      speed: nextSpeed,
      lean,
      charge,
      turbo,
      slope: p.onGround ? Math.atan(grade) : old.slope || 0,
      roll: old.roll || 0,
    },
    cmd: {
      ...cmd,
      fwd: pipe?.air ? 0 : travelSpeed * Math.cos(p.onGround ? Math.atan(grade) : old.slope || 0) / MOTION_SCALE,
      right: 0,
      yaw,
      pitch: 0,
      freeWalk: false,
      buttons: cmd.buttons & 1,
      duck: false,
      sit: false,
    },
  };
}

export const wheelMotion = {
  runSpeed: MOTION_SCALE,
  walkSpeed: MOTION_SCALE,
  airAccel: undefined,
  jumpVelocity: 7, // m/s upward on level ground
};

// Keep vertical airs over the coping until the board returns to it. Driving out of the
// captured chord requires an escape; ordinary steering still works everywhere else.
export function advancePipe(before, next, half, gravity = 28) {
  const ride = next.monowheel,
    pipe = ride?.pipe;
  if (!pipe) return;
  const release = () => {
    delete ride.pipe;
    ride.escape = 0.9;
  };
  if (!(half > 0) || ![half, pipe.yaw, pipe.lane, pipe.air ?? 0, ride.speed,
      before.x, before.y, before.z, before.vy, next.x, next.y, next.z,
      next.vx, next.vy, next.vz, gravity].every(Number.isFinite)) {
    release();
    return;
  }
  const rad = Math.PI / 180,
    a = pipe.yaw * rad,
    fx = Math.sin(a),
    fz = Math.cos(a);
  // Collisions may shove a rider out of the lane. Relinquish it where the physics
  // leaves the rider, so capturing a pipe cannot pull the board through a wall.
  if (Math.abs(next.x * fz - next.z * fx - pipe.lane) > 0.12) {
    release();
    return;
  }
  if (pipe.air) {
    if (!next.onGround) return;
    const yaw = (pipe.yaw + 180) % 360;
    ride.pipe = { yaw, lane: -pipe.lane };
    // The solver has already zeroed vy on contact. Recover its speed at
    // the landing height; a ceiling or a raised landing can shorten the air.
    const impact = Math.sqrt(Math.max(0, before.vy ** 2 + 2 * gravity * (before.y - next.y)));
    ride.speed = Math.sign(pipe.air) * Math.min(Math.abs(pipe.air), impact);
    next.yaw = yaw;
    const flat = pipe.surface ? ride.speed / Math.hypot(1, wheelGrade(next.x, next.z, yaw, half)) : ride.speed;
    next.vx = -fx * flat;
    next.vz = -fz * flat;
    return true;
  }
  const radius = Math.hypot(next.x, next.z),
    lip = half * 0.965;
  const speed = Math.hypot(next.vx, next.vz);
  if (
    !before.onGround || radius < lip ||
    Math.hypot(before.x, before.z) >= lip ||
    (ride.h === undefined ? speed : Math.abs(ride.speed)) < 3 ||
    next.x * next.vx + next.z * next.vz <= 0
  )
    return;
  // Intersect the actual step with the lip. Keep the collision solver's
  // lateral position along the step, including small shifts within the lane.
  const dx = next.x - before.x, dz = next.z - before.z;
  const length = Math.hypot(dx, dz);
  const ux = dx / length, uz = dz / length;
  const along = before.x * ux + before.z * uz;
  const across = before.x * uz - before.z * ux;
  const travel = Math.sqrt(Math.max(0, lip * lip - across * across)) - along;
  const x = before.x + ux * travel, z = before.z + uz * travel;
  const rise = bowlHeight(x, z, half) - bowlHeight(before.x, before.z, half);
  const surface = ride.h !== undefined;
  const up = surface ? Math.sqrt(Math.max(0, ride.speed ** 2 - 2 * gravity * rise)) : speed;
  if (!(up > 0) || !Number.isFinite(up)) return;
  next.x = x;
  next.z = z;
  next.y = before.y + rise;
  next.onGround = false;
  next.vy = up;
  next.vx = next.vz = 0;
  ride.speed = Math.sign(ride.speed || 1) * up;
  ride.pipe = { ...pipe, air: ride.speed, ...(surface && { surface }) };
}
