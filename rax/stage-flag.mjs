// A Verlet cloth in metres, local to its mast. The first column stays on the halyard.
import { STAGE_FLAG } from './stage-furniture.mjs';

const COLS = 11,
  ROWS = 6,
  COUNT = COLS * ROWS;
const STEP = 1 / 60,
  DX = 2.05 / (COLS - 1),
  DY = 1 / (ROWS - 1);
const TOP = STAGE_FLAG.height - 0.18,
  PIN_X = STAGE_FLAG.radius;
const index = (c, r) => r * COLS + c;
const links = [];
for (let r = 0; r < ROWS; r++)
  for (let c = 0; c < COLS; c++) {
    // Warp, weft and bias preserve the weave. The softer two-column links resist sharp folds.
    for (const [dc, dr, strength] of [
      [1, 0, 1],
      [0, 1, 1],
      [1, 1, 0.74],
      [-1, 1, 0.74],
      [2, 0, 0.12],
    ]) {
      if (c + dc < 0 || c + dc >= COLS || r + dr >= ROWS || (!c && !dc)) continue;
      links.push({
        a: index(c, r),
        b: index(c + dc, r + dr),
        length: Math.hypot(dc * DX, dr * DY),
        strength,
      });
    }
  }

export class StageFlag {
  constructor() {
    this.points = new Float64Array(COUNT * 3);
    this.previous = new Float64Array(COUNT * 3);
    this.vertices = new Float32Array((COLS - 1) * (ROWS - 1) * 6 * 6);
    this.tick = null;
  }
  reset(wind) {
    const speed = Math.hypot(wind.x, wind.z),
      dx = speed ? wind.x / speed : 1,
      dz = speed ? wind.z / speed : 0;
    const angle = Math.atan2(1.2 + 0.95 * speed * speed, 9.8);
    for (let r = 0; r < ROWS; r++)
      for (let c = 0; c < COLS; c++) {
        const i = 3 * index(c, r),
          reach = DX * c * Math.sin(angle);
        this.points[i] = PIN_X + reach * dx;
        this.points[i + 1] = TOP - DY * r - DX * c * Math.cos(angle);
        this.points[i + 2] = reach * dz + 0.06 * Math.sin(c * 0.9) * Math.sin(r * 0.65);
      }
    this.previous.set(this.points);
  }
  step(wind, seconds) {
    const p = this.points,
      old = this.previous;
    const horizontal = Math.hypot(wind.x, wind.z),
      speed = Math.min(18, horizontal);
    const sideX = horizontal ? -wind.z / horizontal : 0;
    const sideZ = horizontal ? wind.x / horizontal : 0;
    const damping = 0.94 + 0.045 * Math.min(1, speed / 5);
    const pressure = 0.42 * speed ** 1.6,
      overtone = Math.min(1, speed / 12) * 0.4;
    for (let r = 0; r < ROWS; r++)
      for (let c = 1; c < COLS; c++) {
        const i = 3 * index(c, r);
        const vx = (p[i] - old[i]) / STEP,
          vy = (p[i + 1] - old[i + 1]) / STEP,
          vz = (p[i + 2] - old[i + 2]) / STEP;
        const dx = wind.x - vx,
          dy = wind.y - vy,
          dz = wind.z - vz;
        const drag = 0.74 * Math.min(18, Math.hypot(dx, dy, dz));
        // Crosswind pressure sheds a travelling fold down the loose edge.
        const flutter =
          pressure *
          (Math.sin(seconds * 4.5 - c * 0.64 + r * 0.31) + overtone * Math.sin(seconds * 10.1 - c * 1.08));
        old[i] = p[i];
        old[i + 1] = p[i + 1];
        old[i + 2] = p[i + 2];
        p[i] += STEP * (damping * vx + STEP * (drag * dx + sideX * flutter));
        p[i + 1] += STEP * (damping * vy + STEP * (drag * dy - 9.81));
        p[i + 2] += STEP * (damping * vz + STEP * (drag * dz + sideZ * flutter));
      }
    for (let pass = 0; pass < 6; pass++) {
      for (const link of links) {
        const a = link.a * 3,
          b = link.b * 3;
        const dx = p[b] - p[a],
          dy = p[b + 1] - p[a + 1],
          dz = p[b + 2] - p[a + 2];
        const d = Math.sqrt(dx * dx + dy * dy + dz * dz) || 0.00001;
        const wa = link.a % COLS ? 1 : 0,
          wb = link.b % COLS ? 1 : 0;
        const correction = (link.strength * (1 - link.length / d)) / (wa + wb);
        p[a] += wa * correction * dx;
        p[a + 1] += wa * correction * dy;
        p[a + 2] += wa * correction * dz;
        p[b] -= wb * correction * dx;
        p[b + 1] -= wb * correction * dy;
        p[b + 2] -= wb * correction * dz;
      }
      // The brass stays clear of the cloth when it wraps around on a wind shift.
      for (let n = 1; n < COUNT; n++)
        if (n % COLS) {
          const i = n * 3,
            d = Math.hypot(p[i], p[i + 2]);
          if (d < PIN_X && d > 0.000001) {
            p[i] *= PIN_X / d;
            p[i + 2] *= PIN_X / d;
          }
        }
    }
  }
  update(seconds, air) {
    const tick = Math.floor(seconds * 60 + 0.00001);
    if (this.tick === tick) return this.vertices;
    if (this.tick === null || tick < this.tick || tick - this.tick > 15) {
      this.reset(air(tick * STEP));
      this.tick = tick;
    }
    while (this.tick < tick) {
      const t = ++this.tick * STEP;
      this.step(air(t), t);
    }
    this.writeMesh();
    return this.vertices;
  }
  writeMesh() {
    const p = this.points,
      out = this.vertices;
    let to = 0;
    for (let r = 0; r < ROWS - 1; r++)
      for (let c = 0; c < COLS - 1; c++) {
        const a = 3 * index(c, r),
          b = a + 3,
          d = a + 3 * COLS,
          e = d + 3;
        const ux = p[b] - p[a],
          uy = p[b + 1] - p[a + 1],
          uz = p[b + 2] - p[a + 2];
        const vx = p[d] - p[a],
          vy = p[d + 1] - p[a + 1],
          vz = p[d + 2] - p[a + 2];
        const nx = uy * vz - uz * vy,
          ny = uz * vx - ux * vz,
          nz = ux * vy - uy * vx;
        const light =
          0.65 + (0.35 * Math.abs(0.42 * nx + 0.8 * ny + 0.43 * nz)) / (Math.hypot(nx, ny, nz) || 1);
        const stripe = c === 8 || c === 9;
        const cross = c >= 2 && c <= 6 && (c - 2 === r || 6 - c === r);
        const red = stripe ? 1 : cross ? 1 : 0.8,
          green = stripe ? 0.73 : cross ? 0.94 : 0.1,
          blue = stripe ? 0.16 : cross ? 0.94 : 0.47;
        for (const i of [a, b, e, a, e, d]) {
          out[to++] = p[i];
          out[to++] = p[i + 1];
          out[to++] = p[i + 2];
          out[to++] = red * light;
          out[to++] = green * light;
          out[to++] = blue * light;
        }
      }
  }
}
