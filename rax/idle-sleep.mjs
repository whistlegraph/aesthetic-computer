// 🌙 Idle sleep: the room under an up prompt turns slowly, then holds
// its last picture once nobody has moved for `quiet` ms. Each frame the
// projector walks every triangle in the room, a quarter of a core a window
// (2026-12-12, @jeffrey: "does rax have a kind of sleep or standby mode so it
// doesnt have a high runtime cost"), and four prompts in a split stood at
// 20 fps. A held picture costs nothing. `wake` (a pointer over the prompt, a
// word from the host, a change in the room) brings the turn straight back.
export function idleSleep({ quiet = 4000 } = {}) {
  let wokeAt = null, slept = false;
  return {
    wake(now) { wokeAt = now; slept = false; },
    get slept() { return slept; },
    // `parked`: the paper is up and still. `busy`: the room is still being built or shown.
    asleep(now, { parked, busy }) {
      if (wokeAt === null || !parked || busy) { wokeAt = now; slept = false; return false; }
      slept = now - wokeAt >= quiet;
      return slept;
    },
  };
}

// Keep the live room moving under Prompt. The cold preview also sleeps
// once quiet. Neither limit applies to the prompt's own frame loop.
export const PAPER_FPS = 15, BACKGROUND_PAPER_FPS = 6;

// Carry fractional display frames across draws. After a stall, start
// from the current frame without replaying missed draws.
export function livePaperPacer() {
  let due = 0, interval = 0;
  return (now, ceiling) => {
    const step = 1000 / ceiling;
    if (step !== interval || now - due >= step) due = now;
    interval = step;
    if (now + 0.5 < due) return false;
    due += step;
    return true;
  };
}

// Show the room one world step behind real time. Each display tick moves
// from the previous camera pose toward the newest one, never past it.
const paperStep = 1000 / PAPER_FPS;
const dot = (a, b) => a[0]*b[0] + a[1]*b[1] + a[2]*b[2];

export class PaperMotion {
  rows = new Float32Array(12);
  previous = null;
  interval = 0;

  sample(p, now, room, width, height) {
    const prev = this.previous;
    this.interval = 0;
    if (!p) { this.previous = null; return 0; }
    const { x, y, z } = p.eye;
    const { right, up, forward, stretch = 1 } = p;
    const sx = p.sx * stretch, sy = p.sy * stretch;
    const ox = p.shiftX || 0, oy = p.shiftY || 0;
    this.previous = { now, room, width, height, x, y, z, right, up, forward, sx, sy, ox, oy };
    if (!prev || room !== prev.room || width !== prev.width || height !== prev.height ||
        now <= prev.now || now - prev.now > 2 * paperStep ||
        dot(forward, prev.forward) < .98 || dot(right, prev.right) < .98) return 0;
    const delta = [x - prev.x, y - prev.y, z - prev.z];
    if (dot(delta, delta) > 16) return 0;

    // Transform (flat NDC x, y, 1, inverse depth) into the previous
    // camera's homogeneous coordinates. Translation gives near edges
    // more parallax than distant ones.
    const m = this.rows;
    const row = (i, axis, scale, shift) => {
      const a = axis.map((v, j) => v * scale + prev.forward[j] * shift);
      m[i] = dot(a, right) / sx;
      m[i+1] = dot(a, up) / sy;
      m[i+2] = dot(a, forward) - ox*m[i] - oy*m[i+1];
      m[i+3] = dot(a, delta);
    };
    row(0, prev.right, prev.sx, prev.ox);
    row(4, prev.up, prev.sy, prev.oy);
    row(8, prev.forward, 1, 0);
    // A stationary picture needs no extra submissions.
    if (!m.some((v, i) => Math.abs(v - (i % 5 === 0 ? 1 : 0)) > 1e-5)) return 0;
    this.interval = now - prev.now;
    return this.phase(now);
  }

  phase(now) {
    return this.interval ? Math.max(0, Math.min(1, (this.previous.now + paperStep - now) / this.interval)) : 0;
  }
}
