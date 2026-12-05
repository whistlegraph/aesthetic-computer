import { bowlHeight } from './skate-bowl.mjs';
// Rax's ground board borrows Oskiewar's tire, twin decks, five spokes and speed-charged turbo.
// The public model proportions are in xbox/live/objects/monowheel.lisp.
export const WHEEL_BAYS = [
  { id: 'monowheel-1', x: -7, z: 2, yaw: 0 },
  { id: 'monowheel-2', x: -8.5, z: 2, yaw: 0 },
  { id: 'skateboard-1', x: -7, z: 4.2, yaw: 0 },
];
export const isMonowheel = (board) => boardType(board) === 'monowheel';
export const boardType = (board) => {
  const id = typeof board === 'string' ? board : Array.isArray(board) ? board[0] : board?.id;
  return id?.startsWith('monowheel-') ? 'monowheel' : id?.startsWith('skateboard-') ? 'skateboard' : null;
};
export const isRideBoard = (b) => !!boardType(b);
export const WHEEL_RADIUS = 0.28;
const CRUISE = 9,
  TURBO = 14,
  TOP_SPEED = 19;

// Sample under the front and back deck. Beyond the lip the board keeps its last pitch in the air.
export function wheelGrade(x, z, yaw, half) {
  if (!half || Math.hypot(x, z) > half) return 0;
  const angle = (yaw * Math.PI) / 180,
    dx = 0.25 * Math.sin(angle),
    dz = 0.25 * Math.cos(angle);
  const surface = (x, z) => {
    const scale = Math.min(1, half / (Math.hypot(x, z) || 1));
    return bowlHeight(x * scale, z * scale, half);
  };
  return (surface(x + dx, z + dz) - surface(x - dx, z - dz)) / 0.5;
}

export function wheelDrive(p, cmd, dt, grade = 0, half = 0) {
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
  const charge = p.onGround && groundSpeed < 3 ? 0
    : Math.min(1, (old.charge || 0) + (groundSpeed > 7 ? dt / .9 : 0));
  const turbo = charge >= 1;
  const cap = p.onGround ? groundSpeed + .6 : Infinity;
  const speed = Math.sign(old.speed || 0) * Math.min(Math.abs(old.speed || 0), cap);
  // A push tops out before a good descent. Gravity acts along the horizontal
  // projection of the bank, and crouching loads the curved transition.
  const throttle = pipe ? along : stick;
  const cruise = (turbo ? TURBO : CRUISE) * Math.abs(throttle);
  const push = Math.abs(throttle) > .01
    ? Math.sign(throttle) * Math.min(10 * Math.abs(throttle), Math.max(0, cruise - speed * Math.sign(throttle)) / dt)
    : -Math.sign(speed) * Math.min(1.6, Math.abs(speed) / dt);
  const gravity = -24 * grade / (1 + grade * grade);
  const pump = cmd.duck && Math.abs(speed) > .5 && Math.abs(grade) > .18
    ? Math.sign(speed) * Math.min(1, Math.abs(grade)) * 21 : 0;
  const nextSpeed = p.onGround
    ? Math.max(-TOP_SPEED, Math.min(TOP_SPEED, speed + (push + gravity + pump) * dt))
    : speed;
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
      speed: nextSpeed,
      lean,
      charge,
      turbo,
      slope: p.onGround ? Math.atan(grade) : old.slope || 0,
      roll: old.roll || 0,
    },
    cmd: {
      ...cmd,
      fwd: pipe?.air ? 0 : nextSpeed / TOP_SPEED,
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
  runSpeed: TOP_SPEED,
  walkSpeed: TOP_SPEED,
  airAccel: undefined,
  jumpVelocity: 7,
};

// Keep vertical airs over the coping until the board returns to it. Driving out of the
// captured chord requires an escape; ordinary steering still works everywhere else.
export function advancePipe(before, next, half) {
  const ride = next.monowheel,
    pipe = ride?.pipe;
  if (!pipe || !half) return;
  const rad = Math.PI / 180,
    a = pipe.yaw * rad,
    fx = Math.sin(a),
    fz = Math.cos(a);
  // Collisions may shove a rider out of the lane. Relinquish it where the physics
  // leaves the rider, so capturing a pipe cannot pull the board through a wall.
  if (Math.abs(next.x * fz - next.z * fx - pipe.lane) > 0.12) {
    delete ride.pipe;
    ride.escape = 0.9;
    return;
  }
  if (pipe.air) {
    if (!next.onGround) return;
    const yaw = (pipe.yaw + 180) % 360;
    ride.pipe = { yaw, lane: -pipe.lane };
    ride.speed = pipe.air;
    next.yaw = yaw;
    next.vx = -fx * pipe.air;
    next.vz = -fz * pipe.air;
    return;
  }
  const radius = Math.hypot(next.x, next.z),
    lip = half * 0.965;
  const speed = Math.hypot(next.vx, next.vz);
  if (
    radius < lip ||
    Math.hypot(before.x, before.z) >= lip ||
    speed < 3 ||
    next.x * next.vx + next.z * next.vz <= 0
  )
    return;
  const toward = Math.sign(ride.speed || 1);
  next.onGround = false;
  next.vy = Math.max(next.vy, Math.min(10, 3.2 + speed * 0.48));
  next.vx = next.vz = 0;
  ride.pipe = { ...pipe, air: speed * toward };
}
