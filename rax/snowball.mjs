// ❄️ The snowball fight (2026-12-24, @jeffrey: "we can have rax snowball
// fight as the ONLY activity in the bowl"): the one game of the holiday
// bowl. A press packs a ball out of the snow underfoot and throws it, so
// there is nothing to pick up. A hit shoves and scores and never hurts: a
// body is one point and a head is two. The first to GOAL takes the round.
//
// A ball is told once, by where and when it left the hand, and is a pure
// function of the room's tick from there. The room sweeps that curve and
// every page draws it, with nothing to interpolate.
import { HZ, muzzleAt, actionRay } from './world.mjs';

export const SNOW = Object.freeze({
  speed: 19, loft: 2.4, gravity: 15, carry: .45, // (m/s along the aim, m/s up, m/s², the share of the thrower's own run it keeps)
  rest: Math.round(HZ * .3), life: 4 * HZ, most: 48,
  push: 6.5, lift: 2.6, head: 2, body: 1, goal: 10, cheer: 7 * HZ,
});
const mm = n => Math.round(n * 1000) / 1000;

export function snowLaunch(player) {
  const { dir } = actionRay(player), hand = muzzleAt(player), S = SNOW;
  return { x: mm(hand.x), y: mm(hand.y), z: mm(hand.z),
    vx: mm(dir.x * S.speed + (player.vx || 0) * S.carry),
    vy: mm(dir.y * S.speed + S.loft),
    vz: mm(dir.z * S.speed + (player.vz || 0) * S.carry) };
}
// Where a ball is `seconds` after it was thrown.
export const snowAt = (b, seconds) => ({ x: b.x + b.vx * seconds,
  y: b.y + b.vy * seconds - SNOW.gravity * seconds * seconds / 2, z: b.z + b.vz * seconds });

// On the wire: [id, seat, tick thrown, x, y, z, vx, vy, vz].
export const packBall = b => [b.id, b.owner, b.born, b.x, b.y, b.z, b.vx, b.vy, b.vz];
export const readBall = ([id, owner, born, x, y, z, vx, vy, vz]) => ({ id, owner, born, x, y, z, vx, vy, vz });

const canThrow = p => p?.alive && !p.skyEntry && !p.midlife && !p.seaTicks && p.remote == null && !p.highBar;

export class SnowFight {
  balls = [];
  winner = null; // { seat, until }: the round's cheer. Balls still fly and score nothing.

  toss(match, s) {
    const p = s.player;
    if (!canThrow(p) || match.tick < (s.snowReady || 0)) return false;
    s.snowReady = match.tick + SNOW.rest;
    this.balls.push({ id: ++match.eventId, owner: p.seat, born: match.tick, ...snowLaunch(p) });
    if (this.balls.length > SNOW.most) this.balls.shift();
    match.emit('snowtoss', { seat: p.seat });
    return true;
  }

  step(match) {
    if (this.winner && match.tick >= this.winner.until) {
      this.winner = null;
      for (const s of match.seats) if (s) s.snow = 0;
    }
    this.balls = this.balls.filter(b => {
      const age = match.tick - b.born;
      if (age <= 0) return true;
      const from = snowAt(b, (age - 1) / HZ), to = snowAt(b, age / HZ);
      const dx = to.x - from.x, dy = to.y - from.y, dz = to.z - from.z, travel = Math.hypot(dx, dy, dz);
      const dir = { x: dx / travel, y: dy / travel, z: dz / travel };
      const met = match.projectileContact(from, dir, travel, match.tick / HZ, b.owner);
      const wall = met.surface && met.surface.t < met.at - .01;
      if (!wall && met.body) { this.#land(match, b, met.body, from, dir, met.at); return false; }
      if (met.surface || met.watcher || met.wing) {
        const t = Math.max(0, (met.surface ? met.surface.t : met.at) - .02);
        match.emit('snowsplat', { attacker: b.owner, at: { x: mm(from.x + dir.x * t), y: mm(from.y + dir.y * t), z: mm(from.z + dir.z * t) } });
        return false;
      }
      return age < SNOW.life && to.y > -30;
    });
  }

  #land(match, b, q, from, dir, t) {
    const at = { x: mm(from.x + dir.x * t), y: mm(from.y + dir.y * t), z: mm(from.z + dir.z * t) };
    const flat = Math.hypot(dir.x, dir.z) || 1, head = at.y > q.y - .2;
    q.vx += dir.x / flat * SNOW.push;
    q.vz += dir.z / flat * SNOW.push;
    q.vy = Math.max(q.vy, SNOW.lift);
    q.onGround = false;
    const thrower = match.seats[b.owner];
    let score;
    if (thrower && !this.winner) {
      score = thrower.snow = (thrower.snow || 0) + (head ? SNOW.head : SNOW.body);
      if (score >= SNOW.goal) this.winner = { seat: b.owner, until: match.tick + SNOW.cheer };
    }
    match.emit('snowsplat', { attacker: b.owner, seat: q.seat, at, ...(head && { head: true }), ...(score && { score }) });
    if (score >= SNOW.goal) match.emit('snowwin', { seat: b.owner });
  }

  snapshot(seats) {
    return { balls: this.balls.map(packBall), scores: seats.map(s => s?.snow || 0),
      ...(this.winner && { winner: this.winner.seat }) };
  }
}
