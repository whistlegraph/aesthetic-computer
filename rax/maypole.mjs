// 🎀 The holiday mast is a maypole (2026-12-24, @jeffrey: "can the pole be a
// may pole / ribbons so people can grab a ribbon and swing it around"). Eight
// ribbons hang loose from the crown and stir in the air ("can the ribbons be
// free floating and not connected to candy canes?"); the canes only stand
// round them. A jump under them takes the nearest: run and it lifts the runner
// off their feet, and round they go. Let go and it streams out in the wind
// until it hangs again. Going round winds the ribbon on to the pole, and it
// stays wound until someone goes back round the other way to undo it. The swing runs in the same command stream as the
// pole's grip, for the room and its predictors. The top is raxbowlpole.mjs's.
import { clearFootwork, FOOTWORK } from './footwork.mjs';
import { RAXBOWLPOLE, poleStop } from './raxbowlpole.mjs';
import { bowlHeight } from './skate-bowl.mjs';
import { heading } from './air.mjs';

const TAU = 2 * Math.PI;
const clamp = (x, lo, hi) => Math.max(lo, Math.min(hi, x));
export const MAYPOLE = Object.freeze({
  count: 8, crown: 11.6, length: 9.9, stake: 2.4, cane: 1.95, // (m: where the ribbons start, how long they are, how far out a cane stands and how tall)
  reach: 1.15, hand: .34, gravity: 20, run: 10, pump: 9, top: 13, cooldown: 24,
  wrap: 1.45, tight: 4 * TAU, // (m of ribbon a turn round the pole takes up, coming as far down it; the most it winds)
});
// A ribbon wound round the pole starts that much lower and is that much
// shorter, so its end still comes to the same height.
export const woundDown = wound => Math.abs(wound || 0) / TAU * M.wrap;
const M = MAYPOLE;
export const caneAt = i => ({ x: Math.sin(i * TAU / M.count) * M.stake, z: Math.cos(i * TAU / M.count) * M.stake });

const able = p => !!p?.alive && p.remote == null && !p.frozen && !p.bike && !p.boat && !p.monowheel && !p.balloon && !p.pole && !p.highBar &&
  !p.seaTicks && !p.skyEntry && !p.prone && !p.layout && !p.limp && !p.obbyGrip && !p.bell && !p.rag;
// The ribbon within reach of a free hand, or -1.
export function ribbonNear(p) {
  if (!able(p) || p.ribbon || p.ribbonCooldown || p.y > 3.6) return -1;
  if (Math.abs(Math.hypot(p.x, p.z) - M.stake) > M.reach) return -1;
  return (Math.round(Math.atan2(p.x, p.z) / TAU * M.count) + M.count) % M.count;
}

// The next body when a ribbon has it, or null for world.move to take the step.
export function stepRibbon(player, cmd, cfg, half) {
  const buttons = cmd.buttons || 0;
  const jump = !cmd.noInput && (cmd.jumpPressed ?? ((buttons & 1) && !(player.footButtons & 1)));
  const drop = !!(buttons & 2) || cmd.rag || cmd.drop;
  const held = player.ribbon;
  const near = !held && jump && !drop ? ribbonNear(player) : -1;
  if (!held && near < 0) return null;
  const dt = 1 / cfg.simHz, p = { ...player, yaw: cmd.yaw ?? player.yaw, pitch: cmd.pitch ?? player.pitch };
  if (!cmd.noInput) p.footButtons = buttons;
  const flat = Math.hypot(p.vx, p.vz);
  const astray = Math.hypot(p.x, p.y + M.hand - M.crown, p.z) > M.length + 4;
  if (held && (jump || drop || astray || !able(player))) {
    delete p.ribbon;
    p.ribbonCooldown = M.cooldown;
    if (jump && !drop && !astray && able(player)) {
      // All of the swing goes with them, and a fast one turns over on the way.
      p.vy = Math.max(p.vy, 0) + 6.5;
      p.airJump = true;
      p.onGround = false;
      if (flat > 8 && p.y > cfg.eyeHeight + .8) {
        p.footTrick = 'sideflip';
        p.footStartSeq = cmd.seq;
        p.footFrames = 0;
        p.flipTicks = FOOTWORK.tuckedTurnTicks;
        p.flipSide = Math.sign(p.vx * p.z - p.vz * p.x) || 1;
        p.flipAngle = Math.PI / 2 * p.flipSide;
        p.flipHeading = Math.atan2(p.vx, p.vz);
      }
    }
    return p;
  }
  if (!held) {
    clearFootwork(p);
    for (const key of ['swimming', 'poolJump', 'leapt', 'landingHit', 'climbYaw', 'sitting']) delete p[key];
    p.crouchT = 0;
    p.ribbon = { i: near, wound: 0, new: 1 }; // (how it was left wound is the room's to say: snowball.mjs)
    p.vy = Math.max(p.vy, 5); // (a hop, to get some air under them)
    p.onGround = false;
  }
  const fwd = cmd.noInput ? 0 : clamp(cmd.fwd || 0, -1, 1), right = cmd.noInput ? 0 : clamp(cmd.right || 0, -1, 1);
  if (p.onGround) {
    const a = p.yaw * Math.PI / 180, s = Math.sin(a), c = Math.cos(a), size = Math.max(1, Math.hypot(fwd, right));
    const grip = 1 - Math.exp(-9 * dt);
    p.vx += ((s * fwd - c * right) / size * M.run - p.vx) * grip;
    p.vz += ((c * fwd + s * right) / size * M.run - p.vz) * grip;
  } else {
    // In the air sideways goes round the pole that way, forward pumps the way they are already going and back slows it.
    const r = Math.hypot(p.x, p.z) || 1, going = Math.hypot(p.vx, p.vz);
    p.vx += right * M.pump * p.z / r * dt;
    p.vz -= right * M.pump * p.x / r * dt;
    if (going > .2) {
      const push = fwd > 0 ? fwd * M.pump * dt : Math.max(-going, fwd * M.pump * dt);
      p.vx += p.vx / going * push;
      p.vz += p.vz / going * push;
    }
    const ease = Math.exp(-.12 * dt);
    p.vx *= ease; p.vz *= ease;
  }
  const speed = Math.hypot(p.vx, p.vz);
  if (speed > M.top) { p.vx *= M.top / speed; p.vz *= M.top / speed; }
  p.vy -= M.gravity * dt;
  p.x += p.vx * dt; p.y += p.vy * dt; p.z += p.vz * dt;
  // The ribbon gives no more than its length: what pulls past it is turned along the swing.
  const turned = Math.atan2(player.z * p.x - player.x * p.z, player.x * p.x + player.z * p.z);
  let wound = (p.ribbon.wound || 0) + (Math.hypot(p.x, p.z) > .3 ? turned : 0);
  if (Math.abs(wound) > M.tight) { // wound tight: it gives them back the other way
    wound = M.tight * Math.sign(wound);
    const r = Math.hypot(p.x, p.z) || 1, tx = p.z / r * Math.sign(wound), tz = -p.x / r * Math.sign(wound), round = p.vx * tx + p.vz * tz;
    if (round > 0) { p.vx -= 1.5 * round * tx; p.vz -= 1.5 * round * tz; }
  }
  p.ribbon = { ...p.ribbon, wound: Math.round(wound * 1000) / 1000 };
  const down = woundDown(wound), length = M.length - down;
  const hy = p.y + M.hand - M.crown + down, d = Math.hypot(p.x, hy, p.z);
  if (d > length) {
    const nx = p.x / d, ny = hy / d, nz = p.z / d, over = Math.min(d - length, .1), out = p.vx * nx + p.vy * ny + p.vz * nz;
    p.x -= nx * over; p.y -= ny * over; p.z -= nz * over;
    if (out > 0) { p.vx -= out * nx; p.vy -= out * ny; p.vz -= out * nz; }
  }
  const floor = bowlHeight(p.x, p.z, half) + cfg.eyeHeight;
  if (p.y <= floor) { p.y = floor; p.vy = Math.max(0, p.vy); p.onGround = true; }
  else if (p.y > floor + .03) p.onGround = false;
  return poleStop(player, p, cfg.playerRadius, p.y - cfg.eyeHeight);
}

// Where both hands hold it.
export const ribbonHand = (p, side) => [p.x + side * .05 * Math.cos(p.yaw * Math.PI / 180), p.y + M.hand - .1 + side * .06, p.z - side * .05 * Math.sin(p.yaw * Math.PI / 180)];

export function maypoleHint(p, input) {
  const jump = input === 'pad' ? '[A]' : input === 'touch' ? 'jump' : '{space}', stick = input === 'pad' ? '[LS]' : input === 'touch' ? 'stick' : '{W}{A}{D}';
  if (p?.pole?.top) return jump + ' flip off';
  if (p?.pole) return (input === 'keys' ? '{W}' : stick) + ' climb, handstand on top   ' + jump + ' launch';
  if (Math.abs(p?.ribbon?.wound || 0) > M.tight - 1) return 'wound tight - ' + stick + ' the other way   ' + jump + ' let go';
  if (p?.ribbon) return stick + ' swing round   ' + jump + ' let go';
  if (ribbonNear(p) >= 0) return jump + ' grab the ribbon';
  return null;
}

// --- What is seen
const INKS = [0xff3b48, 0xfdf6ea, 0x35c96b, 0xffc63a, 0x3f8cff, 0xff6fc4, 0x9b6bff, 0x37d6d0];
const LINKS = 16, WIDE = .075, LOOSE = 7000;

export function createMaypole(model, tint) {
  const crown = model(({ quad, tri }) => {
    // A wreath the ribbons hang from, and over it a plate that takes two palms.
    const n = 20, at = (k, r, y) => [Math.sin(k * TAU / n) * r, y, Math.cos(k * TAU / n) * r];
    for (let k = 0; k < n; k++) {
      const green = k % 5 === 0 ? 0xd9202f : k % 2 ? 0x1f7a3d : 0x2b9950, gold = k % 2 ? 0xffd257 : 0xf1b52f;
      quad(at(k, .2, 11.5), at(k + 1, .2, 11.5), at(k + 1, .34, 11.6), at(k, .34, 11.6), green);
      quad(at(k, .34, 11.6), at(k + 1, .34, 11.6), at(k + 1, .2, 11.72), at(k, .2, 11.72), tint(green, 1.1));
      quad(at(k, .12, 11.86), at(k + 1, .12, 11.86), at(k + 1, .42, 11.95), at(k, .42, 11.95), tint(gold, .8));
      quad(at(k, .42, 11.95), at(k + 1, .42, 11.95), at(k + 1, .42, 12.01), at(k, .42, 12.01), gold);
      tri(at(k, .42, 12.01), at(k + 1, .42, 12.01), [0, 12.01, 0], 0xffe9a0);
    }
  });
  const cane = model(({ quad }) => {
    // Straight up, then a hook over toward the pole (-z).
    const path = [];
    for (let k = 0; k <= 9; k++) path.push([0, k / 9 * (M.cane - .2), 0]);
    for (let k = 1; k <= 7; k++) { const a = k / 7 * Math.PI * .95; path.push([0, M.cane - .2 + .2 * Math.sin(a), -.2 + .2 * Math.cos(a)]); }
    for (let k = 1; k < path.length; k++) for (let j = 0; j < 6; j++) {
      const p = path[k - 1], q = path[k], ink = (k + (j >> 1)) % 3 ? 0xfbf6f0 : 0xe02634;
      const rim = (o, i) => [o[0] + .055 * Math.cos(i * TAU / 6), o[1], o[2] + .055 * Math.sin(i * TAU / 6)];
      quad(rim(p, j), rim(p, j + 1), rim(q, j + 1), rim(q, j), tint(ink, j % 2 ? 1 : .86));
    }
  });
  const ropes = new Map(); // ribbon index, or 'x' + seat for a second hand on one → { at, was, held, loose }
  let last = 0;
  const round = RAXBOWLPOLE.radius + .03;
  const top = (i, wound = 0) => { const a = i * TAU / M.count + wound, r = wound ? round + .02 : .34; return [Math.sin(a) * r, M.crown - woundDown(wound), Math.cos(a) * r]; };
  const line = (a, b) => Array.from({ length: LINKS + 1 }, (_, k) => a.map((v, j) => v + (b[j] - v) * k / LINKS));

  return (draw, { now, weather, players, me, seat, still, wound = [] }) => {
    draw(crown);
    const dt = Math.min(.05, (now - (last || now)) / 1000), t = now / 1000;
    last = now;
    const hands = new Map();
    for (let s = 0; s < Math.max(players.length, seat + 1); s++) {
      const p = s === seat && me ? me : players[s];
      if (!p?.alive || !p.ribbon) continue;
      const i = p.ribbon.i;
      hands.set(hands.has(i) ? 'x' + s : i, { i, to: [p.x, p.y + M.hand, p.z], wound: p.ribbon.wound || 0 });
    }
    for (let i = 0; i < M.count; i++) {
      const c = caneAt(i);
      draw(cane, c.x, 0, c.z, i * TAU / M.count);
      if (!hands.has(i)) hands.set(i, { i, free: true, wound: wound[i] || 0, to: [c.x * .6, 1.75, c.z * .6] });
    }
    for (const key of ropes.keys()) if (!hands.has(key)) ropes.delete(key);
    // The open wind over the bowl, never quite still, stronger up the pole.
    const blow = heading(weather), speed = 2.6 + (weather?.wind || 0) + Math.max(0, (weather?.gust || 0) - (weather?.wind || 0)) * (.5 + .5 * Math.sin(t * .73) * Math.sin(t * .31 + 1));
    const wind = still ? null : [.75, .95, 1.15].map(k => ({ x: blow.x * speed * k, z: blow.z * speed * k }));
    const cloth = model(({ quad }) => {
      for (const [key, { i, to, free, wound }] of hands) {
        const from = top(i, wound);
        // What is wound on lies round the pole, down from the crown.
        const turns = Math.abs(wound) / TAU, cuts = Math.ceil(turns * 14);
        for (let k = 0; k < cuts; k++) {
          const lies = u => { const a = i * TAU / M.count + wound * u, r = round + (u < .04 ? .3 * (1 - u / .04) * .4 : 0); return [Math.sin(a) * r, M.crown - woundDown(wound) * u, Math.cos(a) * r]; };
          const a = lies(k / cuts), b = lies((k + 1) / cuts), ink = tint(INKS[i], .78 + .22 * Math.abs(Math.sin(i + wound * k / cuts)));
          quad([a[0], a[1] + WIDE, a[2]], [b[0], b[1] + WIDE, b[2]], [b[0], b[1] - WIDE, b[2]], [a[0], a[1] - WIDE, a[2]], ink);
        }
        let rope = ropes.get(key);
        if (!rope) { const at = line(from, to); ropes.set(key, rope = { at, was: at.map(p => [...p]), held: false, loose: -1e9 }); }
        if (rope.held && free) rope.loose = now; // let go: it streams out, until it hangs again
        rope.held = !free;
        const age = now - rope.loose, calm = !free ? 0 : age < LOOSE ? 0 : Math.min(1, (age - LOOSE) / 2500);
        if (still) rope.at = line(from, to);
        else for (let steps = 0; steps < 2; steps++) {
          // Hanging, it stands a little out from the pole and leans with a breeze that comes and goes.
          const c = caneAt(i), lean = Math.min(1.9, speed * .32) * (.7 + .5 * Math.sin(t * .8 + i * 1.9));
          const h = dt / 2, link = (M.length - woundDown(wound)) / LINKS;
          for (let k = 1; k <= LINKS; k++) {
            const p = rope.at[k], w = rope.was[k], air = wind[p[1] < 4.5 ? 0 : p[1] < 8 ? 1 : 2];
            // A loose ribbon rides the wind, with a flutter that runs down it and grows toward the end.
            const f = Math.sin(t * 7 - k * .9 + i * 2.1) * (2 + k * .55), up = Math.sin(t * 5.3 - k * .7 + i) * (1.5 + k * .3);
            const pull = [air.x * 3.6 - air.z * .32 * f, up - 8.5 + 1.1 * Math.hypot(air.x, air.z), air.z * 3.6 + air.x * .32 * f];
            const rest = [c.x * .6 + blow.x * lean - blow.z * .22 * f, -8.5 + .3 * up, c.z * .6 + blow.z * lean + blow.x * .22 * f];
            for (let j = 0; j < 3; j++) {
              const v = (p[j] - w[j]) * (1 - 1.6 * h);
              w[j] = p[j];
              p[j] += clamp(v, -.4, .4) + (free ? pull[j] + (rest[j] - pull[j]) * calm : pull[j] * .115) * h * h;
            }
          }
          for (let pass = 0; pass < 10; pass++) {
            for (let j = 0; j < 3; j++) {
              rope.at[0][j] = from[j];
              if (!free) rope.at[LINKS][j] = to[j];
            }
            for (let k = 1; k <= LINKS; k++) {
              const a = rope.at[k - 1], b = rope.at[k], d = Math.hypot(b[0] - a[0], b[1] - a[1], b[2] - a[2]) || 1;
              if (d <= link) continue;
              const over = (d - link) / d, share = k === 1 ? 0 : .5;
              for (let j = 0; j < 3; j++) { const m = (b[j] - a[j]) * over; a[j] += m * share; b[j] -= m * (1 - share); }
            }
          }
          for (const p of rope.at) if (p[1] < .12) p[1] = .12;
          if (!free) rope.at[LINKS] = [...to];
        }
        // The strip, turning over slowly down its length.
        const edge = k => {
          const a = rope.at[Math.max(0, k - 1)], b = rope.at[Math.min(LINKS, k + 1)], p = rope.at[k];
          const d = [b[0] - a[0], b[1] - a[1], b[2] - a[2]], roll = k * .42 + i + (still ? 0 : Math.sin(t * 1.3 + i) * .5);
          let n = [Math.cos(roll), .2, Math.sin(roll)];
          n = [d[1] * n[2] - d[2] * n[1], d[2] * n[0] - d[0] * n[2], d[0] * n[1] - d[1] * n[0]];
          const s = WIDE / (Math.hypot(...n) || 1);
          return [p.map((v, j) => v + n[j] * s), p.map((v, j) => v - n[j] * s), .74 + .26 * Math.abs(Math.sin(roll))];
        };
        let was = edge(0);
        for (let k = 1; k <= LINKS; k++) {
          const is = edge(k), a = tint(INKS[i], was[2]), b = tint(INKS[i], is[2]);
          quad(was[0], was[1], is[1], is[0], [a, a, b, b]);
          was = is;
        }
      }
    });
    draw(cloth, 0, 0, 0, 0, 0, 1, 0, false);
  };
}
