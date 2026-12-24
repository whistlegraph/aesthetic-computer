// ❄️ The snowball fight (2026-12-24, @jeffrey: "we can have rax snowball
// fight as the ONLY activity in the bowl"): the one game of the holiday
// bowl, a scheme everyone who joins is in. A press makes a ball out of the
// snow underfoot, which takes a moment. Then it is in the hand: hold to draw
// it back, let go to throw it, harder the further it was drawn. A hit shoves and scores and never hurts: a
// body is one point and a head is two. The first to GOAL takes the round.
//
// A ball is told once, by where and when it left the hand, and is a pure
// function of the room's tick from there. The room sweeps that curve and
// every page draws it, with nothing to interpolate.
import { HZ, actionRay, clearHand, direction } from './world.mjs';
import { RELEASE, PITCH } from './pitch.mjs';
import { WALK } from './bowl-walk.mjs';
import { MAYPOLE } from './maypole.mjs';

export const SNOW_SCHEME = 'snowball';

export const SNOW = Object.freeze({
  slow: 13, fast: 31, near: 7, far: 15, gravity: 11, carry: .3, // (m/s at a flick and at full draw, how far off it crosses the middle of the look at each, m/s², the share of the thrower's own run toward it that it keeps)
  whip: Math.round(HZ * PITCH.away), // from letting go to the ball leaving the hand
  pack: Math.round(HZ * .85), pull: Math.round(HZ * .65), life: 4 * HZ, most: 48,
  push: 6.5, lift: 2.6, head: 2, body: 1, goal: 10, cheer: 7 * HZ,
});
const mm = n => Math.round(n * 1000) / 1000;

export function snowLaunch(player, pull = 1, slab = null, seen = Infinity) {
  const { origin: o, dir } = actionRay(player), r = direction(player.yaw - 90), S = SNOW, R = RELEASE;
  const hand = clearHand(o, { x: o.x + dir.x * R.ahead + r.x * R.right, y: o.y + dir.y * R.ahead + R.up, z: o.z + dir.z * R.ahead + r.z * R.right }, slab);
  // Thrown so that it goes through the middle of the look, at what is `seen` there or as far as the throw carries: a harder one is flatter.
  const along = Math.max(0, (player.vx || 0) * dir.x + (player.vz || 0) * dir.z);
  const speed = S.slow + (S.fast - S.slow) * pull + along * S.carry, reach = Math.max(1.2, Math.min(seen, S.near + (S.far - S.near) * pull));
  const to = [o.x + dir.x * reach - hand.x, o.y + dir.y * reach - hand.y, o.z + dir.z * reach - hand.z], t = Math.hypot(...to) / speed;
  return { x: mm(hand.x), y: mm(hand.y), z: mm(hand.z),
    vx: mm(to[0] / t), vy: mm(to[1] / t + S.gravity * t / 2), vz: mm(to[2] / t) };
}
// Where a ball is `seconds` after it was thrown.
export const snowAt = (b, seconds) => ({ x: b.x + b.vx * seconds,
  y: b.y + b.vy * seconds - SNOW.gravity * seconds * seconds / 2, z: b.z + b.vz * seconds });

// On the wire: [id, seat, tick thrown, x, y, z, vx, vy, vz].
export const packBall = b => [b.id, b.owner, b.born, b.x, b.y, b.z, b.vx, b.vy, b.vz];
export const readBall = ([id, owner, born, x, y, z, vx, vy, vz]) => ({ id, owner, born, x, y, z, vx, vy, vz });

const canThrow = p => p?.alive && !p.skyEntry && !p.midlife && !p.seaTicks && p.remote == null && !p.highBar;

// Snow underfoot to make one from: the court, the foot of the bank, and the walkway.
export function onSnow(p) {
  const r = Math.hypot(p.x, p.z);
  return !!p.onGround && (r < 11.4 || (r > WALK.inner && r < WALK.outer));
}
// What a hand is doing: making a ball, holding one, drawing back to throw
// it, or on its way through the throw with the ball still in it.
export const HAND = Object.freeze({ pack: 1, hold: 2, pull: 3, whip: 4 });
export const pullOf = (hand, tick) => hand?.[0] === HAND.pull ? Math.min(1, Math.max(0, tick - hand[1]) / SNOW.pull) : 0;
export const packOf = (hand, tick) => hand?.[0] === HAND.pack ? Math.min(1, Math.max(0, tick - hand[1]) / SNOW.pack) : 0;

export class SnowFight {
  balls = [];
  wound = Array(MAYPOLE.count).fill(0); // how far each ribbon is wound round the pole, in radians (maypole.mjs)
  winner = null; // { seat, until }: the round's cheer. Balls still fly and score nothing.

  // One command's trigger. A press on the snow makes a ball, which takes its
  // time. With one in hand, down draws it back and up lets it go.
  hand(match, s, down) {
    const p = s.player, h = s.snowball, fresh = down && !s.snowDown;
    s.snowDown = down;
    if (!canThrow(p)) return;
    if (!h) {
      // (Beside Raxcat an empty hand is hers: one press never both strokes her and makes a ball.)
      if (fresh && match.strokeCat?.(p)) return;
      if (fresh && onSnow(p)) {
        s.snowball = { phase: HAND.pack, at: match.tick };
        match.emit('snowpack', { seat: p.seat, at: { x: mm(p.x), y: mm(p.y - 1), z: mm(p.z) } });
      }
    } else if (h.phase === HAND.hold && fresh) Object.assign(h, { phase: HAND.pull, at: match.tick });
    else if (h.phase === HAND.pull && !down) {
      Object.assign(h, { phase: HAND.whip, pull: Math.round(pullOf([h.phase, h.at], match.tick) * 100) / 100, at: match.tick });
    }
  }
  #away(match, s) {
    const { pull } = s.snowball, p = s.player;
    delete s.snowball;
    const { origin, dir } = actionRay(p), met = match.projectileContact(origin, dir, SNOW.far, match.tick / HZ, p.seat);
    const seen = Math.min(met.at, met.surface?.t ?? Infinity, match.catHere && match.cat ? match.cat.ray(origin, dir, SNOW.far) : Infinity);
    this.balls.push({ id: ++match.eventId, owner: p.seat, born: match.tick, ...snowLaunch(p, pull, match.slab, seen) });
    if (this.balls.length > SNOW.most) this.balls.shift();
    match.emit('snowtoss', { seat: p.seat, pull });
  }

  step(match) {
    // A ribbon stays wound as it was left, for whoever takes it next.
    for (const s of match.seats) {
      const ribbon = s?.player.ribbon;
      if (!ribbon) continue;
      if (ribbon.new) { delete ribbon.new; ribbon.wound = this.wound[ribbon.i]; }
      else this.wound[ribbon.i] = ribbon.wound;
    }
    if (this.winner && match.tick >= this.winner.until) {
      this.winner = null;
      for (const s of match.seats) if (s) s.snow = 0;
    }
    for (const s of match.seats) {
      const h = s?.snowball;
      if (!h) continue;
      if (!canThrow(s.player)) {
        if (!s.player.alive || h.phase === HAND.pack) delete s.snowball;
        else h.phase = HAND.hold;
      } else if (h.phase === HAND.whip) { if (match.tick - h.at >= SNOW.whip) this.#away(match, s); }
      else if (h.phase === HAND.pack && match.tick - h.at >= SNOW.pack) Object.assign(h, { phase: HAND.hold, at: match.tick });
    }
    this.balls = this.balls.filter(b => {
      const age = match.tick - b.born;
      if (age <= 0) return true;
      const from = snowAt(b, (age - 1) / HZ), to = snowAt(b, age / HZ);
      const dx = to.x - from.x, dy = to.y - from.y, dz = to.z - from.z, travel = Math.hypot(dx, dy, dz);
      const dir = { x: dx / travel, y: dy / travel, z: dz / travel };
      const met = match.projectileContact(from, dir, travel, match.tick / HZ, b.owner);
      const cat = match.catHere && match.cat ? match.cat.ray(from, dir, travel) : Infinity;
      if (cat < Math.min(met.at, met.surface?.t ?? Infinity)) { // 🐈
        const at = { x: mm(from.x + dir.x * cat), y: mm(from.y + dir.y * cat), z: mm(from.z + dir.z * cat) };
        match.emit('snowsplat', { attacker: b.owner, ball: b.id, at, cat: true });
        match.emit('cat', { say: match.cat.struck(dir), at });
        return false;
      }
      const wall = met.surface && met.surface.t < met.at - .01;
      if (!wall && met.body) { this.#land(match, b, met.body, from, dir, met.at); return false; }
      if (met.surface || met.watcher || met.wing) {
        const t = Math.max(0, (met.surface ? met.surface.t : met.at) - .02);
        const at = { x: mm(from.x + dir.x * t), y: mm(from.y + dir.y * t), z: mm(from.z + dir.z * t) };
        match.emit('snowsplat', { attacker: b.owner, ball: b.id, at });
        if (match.catHere) match.cat?.notice(at);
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
    if (q.pole?.top) { delete q.pole; q.poleCooldown = HZ / 2; } // (off the top of the maypole)
    const thrower = match.seats[b.owner];
    let score;
    if (thrower && !this.winner) {
      score = thrower.snow = (thrower.snow || 0) + (head ? SNOW.head : SNOW.body);
      if (score >= SNOW.goal) this.winner = { seat: b.owner, until: match.tick + SNOW.cheer };
    }
    match.emit('snowsplat', { attacker: b.owner, ball: b.id, seat: q.seat, at, ...(head && { head: true }), ...(score && { score }) });
    if (score >= SNOW.goal) match.emit('snowwin', { seat: b.owner });
  }

  snapshot(seats) {
    return { balls: this.balls.map(packBall), scores: seats.map(s => s?.snow || 0),
      hands: seats.map(s => s?.snowball ? [s.snowball.phase, s.snowball.at, ...(s.snowball.phase === HAND.whip ? [s.snowball.pull] : [])] : 0),
      wound: this.wound,
      ...(this.winner && { winner: this.winner.seat }) };
  }
}
