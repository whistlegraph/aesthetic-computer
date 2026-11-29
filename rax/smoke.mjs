// 🌫️ Smoke
// A puff of smoke as a small body of hot air, stepped each frame, and how
// much of what is behind it shows through. Until 2026-11-29 a puff rode a
// curve written for it (up and slowing, a sway, a swell) and hid whatever it
// covered. Now it is moved by what moves smoke:
//
//   heat       it leaves hot and is lifted in proportion; the heat is lost
//              to the air in a couple of seconds, and the lift with it
//   the air    it has no engine: it is dragged toward whatever the air is
//              doing where it is (air.mjs: the wind over Los Angeles, its
//              gusts and eddies, the tower's lee), the more so as it thins
//   mixing     it takes in the air it moves through and so grows, faster
//              the harder it is blown about, and always a little
//   its roll   a puff that is moving fast is torn by its own motion and
//              wanders off its line, each its own way; a slow one hangs
//   the floor  it cannot go through the ground: it flattens there and its
//              fall goes outward
//
// As it grows the same smoke fills more room, so it is thinner: `density`
// is 1 as it leaves and falls with the cube of its growth. The picture is
// chosen by it (`level`), and each picture is see-through by how much smoke
// a line of sight passes (`cover`): none is half-clear, a pixel is there or
// it is not, and the fraction that are is what Beer's law says would be dark.
// x is east, z is north, y is up, metres and seconds, as everywhere in rax.

export const SMOKE = {
  lift: 7, // m/s² a puff at full heat is pushed up
  cool: 2.2, // s for its heat to fall to 1/e
  grip: 0.7, // 1/s the air takes hold of a fresh puff; more as it thins
  spread: 0.14, // m/s it grows in still air
  mix: 0.07, // m it grows for each metre it is blown through the air
  stir: 0.55, // 1/s of its own speed that turns sideways: a moving puff rolls, a still one does not
  thick: 4.2, // how dark a line of sight through the middle of a fresh puff is
  levels: [1, 0.55, 0.3, 0.16, 0.08, 0.04], // the densities a picture is made for
};

// A puff: where it is, how it moves, how wide (metres across), how hot (0 to 1).
// (`rate`: how readily this one mixes, 1 the usual. No two puffs are alike, or a whole cloud would thin and go in the same moment.)
export function puff({ x, y, z, vx = 0, vy = 0, vz = 0, size = 1, heat = 1, life = 6, born = 0, floor = 0, rate = 1, ...rest }) {
  return { x, y, z, vx, vy, vz, size, size0: size, heat, life, born, floor, rate, age: 0, ...rest };
}

// One step of `dt` seconds in air moving at `air` ({ x, y, z } m/s) where it is.
export function step(p, dt, air = { x: 0, y: 0, z: 0 }) {
  p.heat *= Math.exp(-dt / SMOKE.cool);
  p.vy += SMOKE.lift * p.heat * dt;
  // (Its roll is by how fast it goes through the air, not over the ground: one carried along with the wind is not torn.)
  const turn = SMOKE.stir * Math.hypot(p.vx - air.x, p.vy - air.y, p.vz - air.z) * dt, own = (p.spin || 0) * 9;
  p.vx += turn * Math.sin(p.y * 0.8 + own + p.age * 1.3); p.vz += turn * Math.cos(p.y * 0.7 + own * 1.7 - p.age * 1.1);
  const rx = p.vx - air.x, ry = p.vy - air.y, rz = p.vz - air.z;
  const grip = Math.min(4, SMOKE.grip * (p.size / p.size0)), keep = Math.exp(-grip * dt);
  p.vx = air.x + rx * keep; p.vy = air.y + ry * keep; p.vz = air.z + rz * keep;
  p.x += p.vx * dt; p.y += p.vy * dt; p.z += p.vz * dt;
  p.size += (SMOKE.spread + SMOKE.mix * Math.hypot(rx, ry, rz)) * p.rate * dt;
  // The floor: its foot rests there, and what it was falling with spreads it.
  const foot = p.floor + p.size * 0.3;
  if (p.y < foot) {
    p.y = foot;
    if (p.vy < 0) { p.size += -p.vy * dt * 0.5; p.vy = 0; }
  }
  p.age += dt;
  return p;
}

// How much smoke is in a metre of it, 1 as it leaves: the same smoke in a
// ball `size / size0` times as wide. It is let go over the last third of its life.
export function density(p) {
  const grown = p.size0 / p.size, k = p.age / p.life;
  return grown * grown * grown * (k < 0.67 ? 1 : Math.max(0, 1 - (k - 0.67) / 0.33));
}
export const gone = (p) => p.age >= p.life || density(p) < SMOKE.levels.at(-1) * 0.5;

// Which picture: the one made for the nearest density at or under this one.
export function level(d) {
  for (let i = 0; i < SMOKE.levels.length; i++) if (d >= SMOKE.levels[i] * 0.74) return i;
  return SMOKE.levels.length - 1;
}

// How much of a line of sight is covered (0 clear, 1 dark) through `through`
// of a puff (1: a line through its middle) at a density.
export const cover = (through, d) => 1 - Math.exp(-SMOKE.thick * d * through);

// An ordered 4 × 4 screen: a pixel at (i, j) is drawn where the cover is over this.
const BAYER = [0, 8, 2, 10, 12, 4, 14, 6, 3, 11, 1, 9, 15, 7, 13, 5];
export const screenAt = (i, j) => (BAYER[(j & 3) * 4 + (i & 3)] + 0.5) / 16;

// How much of a heap of balls ([x, y, radius]) a line of sight at (x, y)
// passes through, as a fraction of the widest ball's width.
export function through(lobes, x, y) {
  let sum = 0, widest = 0;
  for (const [lx, ly, r] of lobes) {
    widest = Math.max(widest, r);
    const d2 = (x - lx) ** 2 + (y - ly) ** 2;
    if (d2 < r * r) sum += Math.sqrt(r * r - d2);
  }
  return widest ? sum / widest : 0;
}
