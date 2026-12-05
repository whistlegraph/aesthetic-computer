import { bowlHeight } from './skate-bowl.mjs';
// Rax's ground board borrows Oskiewar's tire, twin decks, five spokes and speed-charged turbo.
// The public model proportions are in xbox/live/objects/monowheel.lisp.
export const WHEEL_BAYS = [
  { x: -7, z: 2, yaw: 0 },
  { x: -8.5, z: 2, yaw: 0 },
];
export const isMonowheel = (board) =>
  String(Array.isArray(board) ? board[0] : board?.id).startsWith('monowheel-');
export const WHEEL_RADIUS = 0.28;
const CRUISE = 9,
  TURBO = 14;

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

export function wheelDrive(p, cmd, dt, grade = 0) {
  const old = p.monowheel;
  const groundSpeed = Math.hypot(p.vx || 0, p.vz || 0);
  const charge =
    p.onGround && groundSpeed < 3 ? 0 : Math.min(1, (old.charge || 0) + (groundSpeed > 7 ? dt / 0.9 : 0));
  const turbo = charge >= 1,
    throttle = cmd.fwd || 0;
  const speed = Math.sign(old.speed || 0) * Math.min(Math.abs(old.speed || 0), groundSpeed + 0.6);
  const wanted = throttle * (throttle < 0 ? 5 : turbo ? TURBO : CRUISE);
  const accel = throttle ? 10 : 2.1;
  const downhill = (-9 * grade) / Math.hypot(1, grade);
  const nextSpeed = p.onGround
    ? Math.max(
        -TURBO,
        Math.min(TURBO, speed + downhill * dt + Math.max(-accel * dt, Math.min(accel * dt, wanted - speed)))
      )
    : speed;
  const lean = (old.lean || 0) + ((cmd.right || 0) - (old.lean || 0)) * (1 - Math.exp(-10 * dt));
  const yaw = (p.yaw - lean * Math.sign(nextSpeed || 1) * (p.onGround ? 118 : 40) * dt + 360) % 360;
  return {
    state: {
      speed: nextSpeed,
      lean,
      charge,
      turbo,
      slope: p.onGround ? Math.atan(grade) : old.slope || 0,
      roll: old.roll || 0,
    },
    cmd: {
      ...cmd,
      fwd: nextSpeed / TURBO,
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

export const wheelMotion = { runSpeed: TURBO, walkSpeed: TURBO, airAccel: undefined, jumpVelocity: 7 };

export function wheelModels(model, turbo = false) {
  const k = WHEEL_RADIUS / 24,
    mid = turbo ? 0xd9a8ff : 0xb8bac1,
    accent = turbo ? 0xb441ff : 0xcd4175;
  const point = (x, radius, angle) => [x * k, radius * k * Math.cos(angle), radius * k * Math.sin(angle)];
  const tire = model(({ quad, tri }) => {
    for (let i = 0; i < 16; i++) {
      const a = (i * Math.PI) / 8,
        b = ((i + 1) * Math.PI) / 8;
      quad(
        point(-13, 24, a),
        point(13, 24, a),
        point(13, 24, b),
        point(-13, 24, b),
        i % 2 ? 0x23242c : 0x393a42
      );
      for (const sign of [-1, 1]) {
        const x = sign * 13;
        quad(point(x, 24, a), point(x, 24, b), point(x, 17, b), point(x, 17, a), 0x292a30);
        quad(point(x, 17, a), point(x, 17, b), point(x, 14, b), point(x, 14, a), mid);
        tri(point(x, 0, 0), point(x, 14, a), point(x, 14, b), 0x34323a);
      }
    }
    for (const sign of [-1, 1])
      for (let i = 0; i < 5; i++) {
        const a = (i * 2 * Math.PI) / 5;
        quad(
          point(sign * 13.3, 2, a - 0.4),
          point(sign * 13.3, 15, a - 0.09),
          point(sign * 13.3, 15, a + 0.09),
          point(sign * 13.3, 2, a + 0.4),
          accent
        );
      }
  });
  const deck = model(({ box }) => {
    for (const s of [-1, 1]) {
      box(0, 4 * k, s * 40 * k, 38 * k, 5 * k, 40 * k, accent, accent, accent);
      box(0, 7 * k, s * 40 * k, 38 * k, 2 * k, 40 * k, 0x292830, 0x17181e, 0x191920);
      const lamp = s > 0 ? 0xedf7fb : 0xf93e3e;
      box(0, 4 * k, s * 60 * k, 28 * k, 4 * k, k, lamp, lamp, lamp);
    }
  });
  return { tire, deck };
}
