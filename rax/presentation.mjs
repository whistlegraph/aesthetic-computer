import { clamp, HZ, INTERP_TICKS } from './world.mjs';

const axes = ['x', 'y', 'z'];
// Waiting for another player and active play both advance the same local body.
export const predictsMovement = phase => phase === 'waiting' || phase === 'playing';
const PROJECTION_SPEED = 12; // m/s, matching the horizontal cap in net.mjs interpolate
export const AHEAD_TICKS = 12; // a fifth of a second of a walk carried on past the newest snapshot

// Presentation alone runs between simulation ticks. Never feed these positions
// back into prediction, collision, commands or authoritative hit detection.
export class LocalPresentation {
  reset(player) {
    this.current = this.previous = player;
    this.error = { x: 0, y: 0, z: 0 };
  }

  // Both interpolation endpoints describe the same walk on either side of a block line.
  translate(dx, dz, dy = 0) {
    if (!this.current) return;
    const shift = (p) => ({ ...p, x: p.x + dx, y: p.y + dy, z: p.z + dz });
    this.previous = shift(this.previous);
    this.current = shift(this.current);
  }

  step(player) {
    if (!this.current || this.current.life !== player.life || this.current.alive !== player.alive) {
      this.reset(player);
      return;
    }
    this.previous = this.current;
    this.current = player;
  }

  correct(player, discontinuity = false) {
    const old = this.current;
    // (A cut is a metre, or three ticks of the body's own speed if that is more: falling off the roof, at 80 m/s one tick the page and the server disagree by is 1.3 m, and a cut there held the eye still for a frame. It is eased out as a smaller one is.)
    const far = Math.max(1, (3 * Math.hypot(player.vx || 0, player.vy || 0, player.vz || 0)) / HZ);
    if (
      !old ||
      discontinuity ||
      old.life !== player.life ||
      old.alive !== player.alive ||
      Math.hypot(old.x - player.x, old.y - player.y, old.z - player.z) > far
    ) {
      this.reset(player);
      return;
    }
    // Rebase both endpoints so a correction cannot pop the interpolation pair.
    // Retain the opposite visual offset and let sample() decay it in real time.
    this.previous = { ...this.previous };
    for (const axis of axes) {
      const delta = player[axis] - old[axis];
      this.previous[axis] += delta;
      this.error[axis] -= delta;
    }
    this.current = player;
    if (Math.hypot(this.error.x, this.error.y, this.error.z) > far) this.reset(player);
  }

  sample(alpha, seconds) {
    if (!this.current) return null;
    const p = { ...this.current },
      t = clamp(alpha, 0, 1);
    // Sample the turn on the same tick as the position, without rewinding
    // through a completed flip when a linked turn changes direction.
    const before = this.previous;
    if (p.footTrick && p.footTrick === before.footTrick && p.footStartSeq === before.footStartSeq &&
        Number.isFinite(before.footFrames) && p.footFrames >= before.footFrames)
      p.footFrames = before.footFrames + (p.footFrames - before.footFrames) * t;
    if (p.layoutT || before.layoutT) p.layoutT = (before.layoutT || 0)*(1-t) + (p.layoutT || 0)*t;
    const decay = Math.exp(-Math.max(0, seconds) / 0.07);
    for (const axis of axes) {
      this.error[axis] *= decay;
      p[axis] =
        this.previous[axis] + (this.current[axis] - this.previous[axis]) * t + this.error[axis];
    }
    return p;
  }
}

// Packet arrival changes the target playback rate, never the rendered tick.
// Both players sample one monotonic timeline; starvation freezes at known data.
export class SnapshotClock {
  // `own`: the clock of one body's own steps (SeatClocks, below). Those come
  // none at a time and then several, so how late the stream runs is how long
  // it stood, whatever it brought when it moved again.
  constructor(own = false) { this.own = own; }
  reset() {
    this.tick = this.latest = this.at = this.sampledAt = undefined;
    this.late = 0;
    this.ahead = 0;
    this.vx = this.vz = this.life = undefined;
  }

  // How far behind the newest word the picture plays, in ticks: the usual
  // few, and more on a link that delivers in clumps (the worst lateness
  // lately, which fades over a few seconds), so others glide instead of
  // stopping and jumping.
  get delay() {
    return INTERP_TICKS + Math.min(30, this.late || 0);
  }

  receive(tick, now, pose) {
    if (this.latest !== undefined && tick <= this.latest) return;
    // A turn or a stop invalidates the old direction. Do not project that
    // walk again in the new direction when only a few steps arrive.
    let scale = 1;
    if (this.own && pose) {
      if (this.ahead) {
        const change = Math.hypot(pose.vx - this.vx, pose.vz - this.vz);
        const speed = Math.hypot(this.vx, this.vz);
        if (pose.life !== this.life || !pose.alive || !(change < speed / 2)) this.ahead = 0;
        else if (speed > PROJECTION_SPEED) scale = PROJECTION_SPEED / speed;
      }
      this.vx = pose.vx; this.vz = pose.vz; this.life = pose.life;
    }
    // Credit only the steps confirmed so far. A partial batch can end
    // behind the position already shown on a walking body's clock.
    if (this.ahead) {
      // Fast riders were projected at the sprint cap. Spend the distance
      // actually drawn, then convert any remainder back to projection time.
      const shown = this.tick + this.ahead * scale;
      this.tick = Math.min(tick, shown);
      this.ahead = this.own ? Math.min(AHEAD_TICKS, (shown - this.tick) / scale) : 0;
    }
    if (this.latest !== undefined && now - this.at < 2000)
      this.late = Math.max((this.late || 0) * 0.995, ((now - this.at) * HZ) / 1000 - (this.own ? 1 : tick - this.latest));
    this.latest = tick;
    this.at = now;
    if (this.tick === undefined) {
      this.tick = tick - INTERP_TICKS;
      this.sampledAt = now;
    }
  }

  sample(now, delay = this.delay) {
    if (this.tick === undefined) return 0;
    const elapsed = Math.max(0, now - this.sampledAt) / 1000;
    this.sampledAt = now;
    const target = Math.min(
      this.latest,
      this.latest + ((now - this.at) * HZ) / 1000 - delay,
    );
    if (elapsed > 0.25 || target - this.tick > 20) {
      this.tick = Math.max(this.tick, target);
    } else {
      const rate = 1 + clamp((target - this.tick) * 0.1, -0.1, 0.1);
      if (this.own) {
        // Spend the frame once, even when it spans the last known step.
        const shown = this.tick + (this.ahead || 0) + elapsed * HZ * rate;
        this.tick = Math.min(this.latest, shown);
        this.ahead = Math.min(AHEAD_TICKS, shown - this.tick);
        return this.tick;
      }
      this.tick = Math.min(this.latest, this.tick + elapsed * HZ * rate);
    }
    // 🕰️ Out of snapshots: how far past the newest the picture has run, for
    // net.mjs `interpolate` to carry a walk on with (a fifth of a second at
    // the most; after that it stands where it was guessed to).
    this.ahead = this.tick >= this.latest && elapsed <= 0.25 ? Math.min(AHEAD_TICKS, (this.ahead || 0) + elapsed * HZ) : 0;
    return this.tick;
  }
}

// A guess is put right over a moment, not at once: when the wire speaks again
// each body is where the snapshots say, and what the picture showed instead is
// kept as an offset that fades. Ground only; a new life or a long way is a cut.
export class RemoteEase {
  constructor() { this.seats = new Map(); }
  reset() { this.seats.clear(); }
  sample(seat, p, guessed, seconds) {
    if (!p) return void this.seats.delete(seat), p;
    let s = this.seats.get(seat);
    if (!s || s.life !== p.life) this.seats.set(seat, (s = { life: p.life, ex: 0, ez: 0, guessed: false, x: p.x, z: p.z }));
    const decay = Math.exp(-Math.max(0, seconds) / 0.12);
    s.ex *= decay; s.ez *= decay;
    if (s.guessed && !guessed) {
      const ex = s.x - p.x, ez = s.z - p.z;
      const gap = Math.hypot(ex, ez);
      if (gap > 0 && gap < 2 && p.alive !== false) {
        // Allow one ordinary forward step on the recovery frame.
        // Ease the remaining error without crossing a stop or a turn.
        const forward = -(ex * (p.vx || 0) + ez * (p.vz || 0)) / gap;
        const step = clamp(forward, 0, PROJECTION_SPEED) * clamp(seconds, 0, .05);
        const keep = Math.max(0, 1 - step / gap);
        s.ex = ex * keep; s.ez = ez * keep;
      } else s.ex = s.ez = 0;
    }
    s.guessed = guessed;
    s.x = p.x + s.ex; s.z = p.z + s.ez;
    return s.ex || s.ez ? { ...p, x: s.x, z: s.z } : p;
  }
}

// Enemies change on the room clock. Carry their last measured velocity for
// up to two ticks between packets, then hold. Ease small prediction errors
// from the pose already on screen. Spawns, deaths and stage changes are
// visible on receipt. These rows are used only by the renderer and sound.
const headTurn = (from, to) => to - from - 360 * Math.round((to - from) / 360);
function sampleHead(track, now) {
  const age = Math.max(0, now - track.at);
  const ticks = Math.min(2, age * HZ / 1000), decay = Math.exp(-age / 40);
  for (let i = 0; i < 4; i++) {
    track.pose[i + 1] = track.row[i + 1] + track.velocity[i] * ticks + track.error[i] * decay;
  }
  if (track.row.length > 7) track.pose[7] = track.row[7] + ticks / HZ;
}

export class HeadPresentation {
  constructor() {
    this.tracks = new Map();
    this.rows = [];
  }
  reset() {
    this.tracks.clear();
    this.rows.length = 0;
    this.tick = undefined;
  }
  receive(rows, tick, now) {
    if (this.tick !== undefined && tick <= this.tick) return;
    const steps = tick - this.tick;
    this.tick = tick;
    this.rows.length = 0;
    for (const row of rows || []) {
      let track = this.tracks.get(row[0]);
      if (!track) {
        track = { pose: [], velocity: [0, 0, 0, 0], error: [0, 0, 0, 0] };
        this.tracks.set(row[0], track);
      } else {
        sampleHead(track, now);
        const near = row[8] == null && track.row[8] == null && steps <= 6 && Math.hypot(track.pose[1] - row[1], track.pose[2] - row[2], track.pose[3] - row[3]) < 1.5;
        for (let i = 0; i < 4; i++) {
          const previous = track.row[i + 1], shown = track.pose[i + 1], value = row[i + 1];
          const delta = i === 3 ? headTurn(previous, value) : value - previous;
          track.velocity[i] = near ? delta / steps : 0;
          track.error[i] = near ? (i === 3 ? headTurn(value, shown) : shown - value) : 0;
        }
        // A head can face the other way on contact. Never extrapolate a
        // one-tick facing change into a second full turn.
        track.velocity[3] = clamp(track.velocity[3], -12, 12);
      }
      track.row = row;
      track.tick = tick;
      track.at = now;
      track.pose.length = row.length;
      for (let i = 0; i < row.length; i++) track.pose[i] = row[i];
      this.rows.push(track.pose);
    }
    for (const [id, track] of this.tracks) if (track.tick !== tick) this.tracks.delete(id);
  }
  motion(id) {
    const v = this.tracks.get(id)?.velocity;
    return v && { vx: v[0] * HZ, vy: v[1] * HZ, vz: v[2] * HZ };
  }
  sample(now) {
    for (const track of this.tracks.values()) sampleHead(track, now);
    return this.rows;
  }
}

// ⏱️ One clock for each body watched, counting that body's own steps (the
// snapshot's `moves`). The server runs a body's commands as they arrive: none
// on a tick when they are late, several on the next. Played back on the
// server's ticks a watched body stops and leaps, and its aim with it; played
// back on its own steps, a little further behind on a link that clumps, it
// walks and turns as evenly as it did on its own screen.
export class SeatClocks {
  constructor() { this.seats = new Map(); }
  reset() { this.seats.clear(); }
  receive(moves, players, now) {
    if (!Array.isArray(moves)) return void this.seats.clear(); // (a server that does not count them: the tick's clock is used)
    for (let seat = 0; seat < moves.length; seat++) {
      if (!players?.[seat]) { this.seats.delete(seat); continue; }
      this.hear(seat, moves[seat], now, players[seat]);
    }
  }
  // One body's step, from either lane (net.mjs BodyTracks). A new body in the
  // seat counts from nothing; a step or a second back is only the socket
  // bringing what a datagram already had.
  hear(seat, step, now, pose) {
    let c = this.seats.get(seat);
    if (!c || (c.latest !== undefined && step < c.latest - HZ)) { c = new SnapshotClock(true); c.reset(); this.seats.set(seat, c); }
    c.receive(step, now, pose);
  }
  // Where in its own steps this body is shown now, or null to use the tick's clock.
  sample(seat, now, dueling = false) {
    const c = this.seats.get(seat);
    if (!c || c.tick === undefined) return null;
    // Six buffered steps can put a rival's feet a full slash behind the
    // hand. Allow two on a steady link and give back the saving as gaps
    // grow. The normal rate limit brings the body forward during the count.
    const delay = dueling ? Math.min(c.delay, 2 + 2*c.late) : c.delay;
    if (c.sampledFor !== now) { c.sampledFor = now; c.shown = c.sample(now,delay); }
    return { tick: c.shown, ahead: c.ahead || 0, delay };
  }
}

// 👣 The room's bodies as this page shows them: its own seat as the room says
// (the page predicts that one itself), every other where it is drawn now
// (`shown(seat)`, or the room's word when there is no picture of it yet).
// What a body sets off by where it stands (a key under a foot, a bell in a
// hand, a hop) is read from these, so it never happens ahead of the body seen
// doing it. An empty seat stays empty whatever `shown` has left of it.
export function shownCast(players, seat, shown) {
  return (players || []).map((p, i) => (i === seat || !p ? p : shown(i) ?? p));
}

// Animate only confirmed mixer changes. Reconnecting establishes a silent baseline.
export class VolumeHud {
  reset() {
    this.target = null;
  }
  value(now) {
    const t = Math.max(0, Math.min(1, (now - this.at) / 135));
    return this.from + (this.target - this.from) * (1 - (1 - t) ** 2);
  }
  update({ percent, muted }, now) {
    if (!Number.isInteger(percent) || percent < 0 || typeof muted !== 'boolean') return;
    if (this.target === percent && this.muted === muted) return;
    const initial = this.target == null;
    this.from = initial ? percent : this.value(now);
    this.target = percent;
    this.muted = muted;
    this.at = now;
    this.flashAt = initial ? -Infinity : now;
    if (initial || muted) {
      this.sounded = percent;
      this.tickAt = -Infinity;
    }
  }
  frame(now) {
    if (this.target == null) return null;
    const percent = Math.round(this.value(now));
    let tick = 0;
    const age = now - this.flashAt;
    if (!this.muted && percent !== this.sounded && now - this.tickAt >= 48) {
      if (age < 240) tick = Math.sign(percent - this.sounded);
      this.sounded = percent;
      this.tickAt = now;
    }
    return { percent, muted: this.muted, tick, blink: age < 320 && age % 160 < 82 };
  }
}
