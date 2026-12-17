// bell-garden, 26.12.09
// An oskie example: walk the garden and ring every bell. Each bell is a note
// of a pentatonic scale; ring all eight and they answer together.
// Arrows or WASD, a pad's left stick, or hold the pointer where to walk.

export const title = "Bell garden";

const FLOOR = 1800; // y grows down; the floor is at 1800.
const RING = 560, BELLS = 8, REACH = 64, EDGE = 1000;
const NOTES = [262, 294, 330, 392, 440, 523, 587, 659];
// Ten colors, by slot: skin, hair, shirt, pants, skirt, shoe, accent, iris,
// lip, blush. On this figure the sleeves take pants and skirt, and the two
// legs take shoe and accent, so those pairs match.
const PALETTE = [[236, 190, 150], [70, 44, 36], [240, 120, 150], [240, 120, 150], [240, 120, 150],
  [60, 70, 120], [60, 70, 120], [50, 90, 140], [200, 90, 100], [245, 150, 150]];

const player = { x: 0, z: 0, heading: Math.PI / 2, speed: 0, phase: 0 };
const cam = { x: 0, z: -950 };
const previous = { ...player, cameraX: cam.x, cameraZ: cam.z };
let bells = [], finale = 0, rounds = 0;

function reset() {
  bells = Array.from({ length: BELLS }, (_, i) => {
    const angle = (i / BELLS) * Math.PI * 2;
    const x = Math.cos(angle) * RING, z = Math.sin(angle) * RING;
    return { x, z, face: Math.atan2(-z, -x), note: NOTES[i], rung: false, near: false, swing: 0 };
  });
}

export function boot(a) {
  const bell = (body, clapper) =>
    "(ink 110 80 55) (slab -34 0 -4 -26 164 4) (slab -34 156 -4 4 164 4) (slab -2 144 -2 2 156 2) " +
    `(ink ${body}) (slab -18 100 -18 18 136 18) (slab -13 136 -13 13 144 13) (ink ${clapper}) (slab -4 92 -4 4 100 4)`;
  a.defineObject("bell", bell("235 185 70", "90 60 35"));
  a.defineObject("bell-rung", bell("255 246 210", "255 140 90"));
  reset();
}

// Screen directions, turned into the ground's: project a step along x and a
// step along z, and solve for the world step that lands where the screen asks.
function ground(a, sx, sy) {
  const o = a.project(player.x, FLOOR, player.z);
  const ex = a.project(player.x + 100, FLOOR, player.z), ez = a.project(player.x, FLOOR, player.z + 100);
  if (o.behind || ex.behind || ez.behind) return [0, 0];
  const ax = ex.x - o.x, ay = ex.y - o.y, bx = ez.x - o.x, by = ez.y - o.y;
  const det = ax * by - bx * ay;
  if (Math.abs(det) < 1e-6) return [0, 0];
  return [(sx * by - bx * sy) / det, (ax * sy - sx * ay) / det];
}

export function sim(a) {
  Object.assign(previous, player, { cameraX: cam.x, cameraZ: cam.z });
  const keys = a.keys(), pad = a.pad(0), pointer = a.pointer();
  const held = (...codes) => codes.some((code) => keys.includes(code));
  let sx = (held("ArrowRight", "KeyD") ? 1 : 0) - (held("ArrowLeft", "KeyA") ? 1 : 0) + pad.leftX;
  let sy = (held("ArrowDown", "KeyS") ? 1 : 0) - (held("ArrowUp", "KeyW") ? 1 : 0) - pad.leftY;
  if (pointer.down) {
    const at = a.project(player.x, FLOOR - 100, player.z);
    const dx = pointer.x - at.x, dy = pointer.y - at.y;
    if (Math.hypot(dx, dy) > 40) [sx, sy] = [dx, dy];
  }
  let [u, v] = ground(a, sx, sy);
  const length = Math.hypot(u, v), moving = Math.hypot(sx, sy) > 0.2 && length > 0;
  if (moving) {
    const want = Math.atan2(v, u);
    const turn = Math.atan2(Math.sin(want - player.heading), Math.cos(want - player.heading));
    player.heading += turn * 0.25;
  }
  player.speed += ((moving ? 7 : 0) - player.speed) * 0.2;
  player.x += Math.cos(player.heading) * player.speed;
  player.z += Math.sin(player.heading) * player.speed;
  const out = Math.hypot(player.x, player.z);
  if (out > EDGE) [player.x, player.z] = [(player.x / out) * EDGE, (player.z / out) * EDGE];
  player.phase += player.speed * 0.045;

  for (const bell of bells) {
    const near = Math.hypot(player.x - bell.x, player.z - bell.z) < REACH;
    if (near && !bell.near) {
      bell.swing = 1;
      bell.rung = true;
      a.tone(bell.note, 0.5);
      a.drum("ding", 0.5, Math.max(-1, Math.min(1, bell.x / RING)));
    }
    bell.near = near;
    bell.swing *= 0.965;
  }
  if (!finale && bells.every((bell) => bell.rung)) {
    finale = 150;
    a.drum("gong", 1);
    for (const hz of [262, 330, 392, 523]) a.tone(hz, 1.2);
    for (const bell of bells) bell.swing = 1;
  }
  if (finale && --finale === 0) {
    rounds += 1;
    for (const bell of bells) bell.rung = false;
  }
  cam.x += (player.x - cam.x) * 0.08;
  cam.z += (player.z - 950 - cam.z) * 0.08;
}

// The figure's joints for this step of the walk, from height above the floor.
function pose(player) {
  const fx = Math.cos(player.heading), fz = Math.sin(player.heading), sx = -fz, sz = fx;
  const pace = Math.min(1, player.speed / 6), step = Math.sin(player.phase) * pace;
  const bob = Math.abs(Math.cos(player.phase)) * 4 * pace;
  const lift = (offset) => Math.max(0, Math.sin(player.phase + offset)) * 16 * pace;
  const at = (side, up, ahead) => [player.x + sx * side + fx * ahead, FLOOR - up, player.z + sz * side + fz * ahead];
  return {
    head: at(0, 196 + bob, 0), look: at(0, 196 + bob, 22), neck: at(0, 170 + bob, 0), pelvis: at(0, 100 + bob, 0),
    "shoulder-l": at(-22, 168 + bob, 0), "shoulder-r": at(22, 168 + bob, 0),
    "elbow-l": at(-26, 132 + bob, -step * 18), "elbow-r": at(26, 132 + bob, step * 18),
    "hand-l": at(-27, 102 + bob, -step * 30), "hand-r": at(27, 102 + bob, step * 30),
    "hip-l": at(-11, 95 + bob, 0), "hip-r": at(11, 95 + bob, 0),
    "knee-l": at(-12, 50, step * 16), "knee-r": at(12, 50, -step * 16),
    "foot-l": at(-12, lift(0), step * 28), "foot-r": at(12, lift(Math.PI), -step * 28),
  };
}

export function paint(a, alpha = 1) {
  // Cameras and joints move between steps. Hits and notes stay in sim.
  const mix = (from, to) => from + (to - from) * alpha;
  const cx = mix(previous.cameraX, cam.x), cz = mix(previous.cameraZ, cam.z);
  a.wipe(150, 196, 214);
  a.camera({ position: [cx, 1290, cz], target: [cx, 1730, cz + 950], fov: 60 });
  const T = 200, N = 6, light = a.shade(0, FLOOR, 0, T, FLOOR, 0, T, FLOOR, T);
  for (let i = -N; i < N; i++) {
    for (let j = -N; j < N; j++) {
      const x = i * T, z = j * T, even = (i + j) & 1;
      const r = Math.round((even ? 98 : 84) * light), g = Math.round((even ? 170 : 150) * light), b = Math.round((even ? 94 : 80) * light);
      a.face(x, FLOOR, z, x + T, FLOOR, z, x + T, FLOOR, z + T, r, g, b);
      a.face(x, FLOOR, z, x + T, FLOOR, z + T, x, FLOOR, z + T, r, g, b);
    }
  }
  const t = a.now() - (1 - alpha) / 60;
  for (const bell of bells) {
    const heading = bell.face + Math.sin(t * 18) * 0.45 * bell.swing;
    a.object(bell.rung ? "bell-rung" : "bell", {}, { x: bell.x, y: FLOOR, z: bell.z, heading });
  }
  const walker = {
    x: mix(previous.x, player.x), z: mix(previous.z, player.z),
    heading: mix(previous.heading, player.heading), speed: mix(previous.speed, player.speed),
    phase: mix(previous.phase, player.phase),
  };
  a.figure(pose(walker), { palette: PALETTE, eyes: "dots", mouth: finale ? "smile" : "neutral", blink: t % 4 < 0.12 });

  const rung = bells.filter((bell) => bell.rung).length, size = 34;
  const count = finale ? "all eight" : `${rung} / ${BELLS}`;
  a.write(count, a.view().width - a.textWidth(count, size) - 40, 36, size, 255, 250, 230);
  if (rounds) a.write(`round ${rounds + 1}`, a.view().width - a.textWidth(`round ${rounds + 1}`, 22) - 40, 84, 22, 235, 245, 255);
}
