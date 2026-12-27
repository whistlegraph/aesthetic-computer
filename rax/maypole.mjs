// 🎀 The mast is a maypole (2026-12-24, @jeffrey: "can the pole be a
// may pole / ribbons so people can grab a ribbon and swing it around"). Eight
// ribbons hang loose from the crown ("can the ribbons be free floating"). A
// jump beside one takes it: run and it lifts the runner off their feet, and
// round they go. They are ropes with a thickness (ribbons.mjs, 2026-12-26):
// going round lays one on the pole and over the others, it stays as it was
// left, and going back the other way undoes it. The swing runs in the same command
// stream as the pole's grip, for the room and its predictors. The top is raxbowlpole.mjs's.
import { clearFootwork, FOOTWORK } from './footwork.mjs';
import { poleStop } from './raxbowlpole.mjs';
import { heading } from './air.mjs';
import { RIBBONS, RIBBON_LINK, Ribbons } from './ribbons.mjs';

const TAU = 2 * Math.PI;
const clamp = (x, lo, hi) => Math.max(lo, Math.min(hi, x));
export const MAYPOLE = Object.freeze({
  hand: .34, gravity: 20, run: 10, pump: 9, top: 13, cooldown: 24,
  least: 2.6, astray: 4, // (m of free ribbon it is wound tight at; how far past its end it slips from the hand)
});
const M = MAYPOLE;

const able = p => !!p?.alive && p.remote == null && !p.frozen && !p.bike && !p.boat && !p.monowheel && !p.balloon && !p.pole && !p.highBar &&
  !p.seaTicks && !p.skyEntry && !p.prone && !p.layout && !p.limp && !p.obbyGrip && !p.bell && !p.rag;
// The ribbon a free hand could take, as the room last told the player, or null.
export const ribbonNear = p => able(p) && !p.ribbon && !p.ribbonCooldown && p.ribbonNear || null;

// The room's tick of them, once everyone has moved. What a player has of their
// ribbon goes on the player: { i, node } which one and where along it, the
// { x, y, z } it pulls from, `a` how far down it that is, how much is `free`
// from there, and how far it has `wound` round the pole.
export function holdRibbons(seats, ribbons, dt) {
  const hands = [], taken = new Set();
  for (const s of seats) {
    const p = s?.player, held = p?.ribbon;
    if (!held) continue;
    if (!p.alive || taken.has(held.i)) { delete p.ribbon; continue; } // (two at once: the first has it)
    taken.add(held.i);
    hands.push({ i: held.i, node: held.node, x: p.x, y: p.y + M.hand, z: p.z });
  }
  ribbons.step(hands, dt);
  for (const s of seats) {
    const p = s?.player;
    if (!p) continue;
    if (p.ribbon) { p.ribbon = { i: p.ribbon.i, node: p.ribbon.node, ...ribbons.bears(p.ribbon.i, p.ribbon.node, [p.x, p.y + M.hand, p.z]) }; delete p.ribbonNear; continue; }
    const near = able(p) ? ribbons.offer(p, M.hand) : null;
    if (near) p.ribbonNear = near; else delete p.ribbonNear;
  }
}

// The next body when a ribbon has it, or null for world.move to take the step.
// `ground(x, z)` is how high they stand there.
export function stepRibbon(player, cmd, cfg, ground = () => 0) {
  const buttons = cmd.buttons || 0;
  const jump = !cmd.noInput && (cmd.jumpPressed ?? ((buttons & 1) && !(player.footButtons & 1)));
  const drop = !!(buttons & 2) || cmd.rag || cmd.drop;
  const held = player.ribbon;
  const near = !held && jump && !drop ? ribbonNear(player) : null;
  if (!held && !near) return null;
  const dt = 1 / cfg.simHz, p = { ...player, yaw: cmd.yaw ?? player.yaw, pitch: cmd.pitch ?? player.pitch };
  if (!cmd.noInput) p.footButtons = buttons;
  const flat = Math.hypot(p.vx, p.vz);
  const astray = held && Math.hypot(p.x - held.x, p.y + M.hand - held.y, p.z - held.z) > held.free + M.astray;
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
    p.ribbon = { ...near };
    delete p.ribbonNear;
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
  const { x, y, z, free, wound } = p.ribbon;
  if (free < M.least && wound) { // wound tight: it gives them back the other way
    const r = Math.hypot(p.x, p.z) || 1, way = Math.sign(wound), tx = p.z / r * way, tz = -p.x / r * way, round = p.vx * tx + p.vz * tz;
    if (round > 0) { p.vx -= 1.5 * round * tx; p.vz -= 1.5 * round * tz; }
  }
  // The ribbon gives no more than what is free of it: what pulls past that is turned along the swing.
  const dx = p.x - x, dy = p.y + M.hand - y, dz = p.z - z, d = Math.hypot(dx, dy, dz);
  if (d > free) {
    const nx = dx / d, ny = dy / d, nz = dz / d, over = Math.min(d - free, .2), out = p.vx * nx + p.vy * ny + p.vz * nz;
    p.x -= nx * over; p.y -= ny * over; p.z -= nz * over;
    if (out > 0) { p.vx -= out * nx; p.vy -= out * ny; p.vz -= out * nz; }
  }
  const floor = ground(p.x, p.z) + cfg.eyeHeight;
  if (p.y <= floor) { p.y = floor; p.vy = Math.max(0, p.vy); p.onGround = true; }
  else if (p.y > floor + .03) p.onGround = false;
  return poleStop(player, p, cfg.playerRadius, p.y - cfg.eyeHeight, true);
}

// Where both hands hold it.
export const ribbonHand = (p, side) => [p.x + side * .05 * Math.cos(p.yaw * Math.PI / 180), p.y + M.hand - .1 + side * .06, p.z - side * .05 * Math.sin(p.yaw * Math.PI / 180)];

export function maypoleHint(p, input) {
  const jump = input === 'pad' ? '[A]' : input === 'touch' ? 'jump' : '{space}', stick = input === 'pad' ? '[LS]' : input === 'touch' ? 'stick' : '{W}{A}{D}';
  if (p?.pole?.top) return jump + ' flip off';
  if (p?.pole) return (input === 'keys' ? '{W}' : stick) + ' climb, handstand on top   ' + jump + ' launch';
  if (p?.ribbon?.wound && p.ribbon.free < M.least + .8) return 'wound tight - ' + stick + ' the other way   ' + jump + ' let go';
  if (p?.ribbon) return stick + ' swing round   ' + jump + ' let go';
  if (ribbonNear(p)) return jump + ' grab the ribbon';
  return null;
}

// --- What is seen
const INKS = [0xff3b48, 0xfdf6ea, 0x35c96b, 0xffc63a, 0x3f8cff, 0xff6fc4, 0x9b6bff, 0x37d6d0];
const N = RIBBONS.links + 1, WIDE = .06, UP = RIBBONS.crown - 11.6;
const ease = t => { t = clamp(t, 0, 1); return t * t * (3 - 2 * t); };

export function createMaypole(model, tint) {
  const crown = model(({ quad, tri }) => {
    // A wreath the ribbons hang from, and over it a plate that takes two palms.
    const n = 20, at = (k, r, y) => [Math.sin(k * TAU / n) * r, y + UP, Math.cos(k * TAU / n) * r];
    for (let k = 0; k < n; k++) {
      const green = k % 5 === 0 ? 0xd9202f : k % 2 ? 0x1f7a3d : 0x2b9950, gold = k % 2 ? 0xffd257 : 0xf1b52f;
      quad(at(k, .2, 11.5), at(k + 1, .2, 11.5), at(k + 1, .42, 11.6), at(k, .42, 11.6), green);
      quad(at(k, .42, 11.6), at(k + 1, .42, 11.6), at(k + 1, .2, 11.72), at(k, .2, 11.72), tint(green, 1.1));
      quad(at(k, .12, 11.86), at(k + 1, .12, 11.86), at(k + 1, .42, 11.95), at(k, .42, 11.95), tint(gold, .8));
      quad(at(k, .42, 11.95), at(k + 1, .42, 11.95), at(k + 1, .42, 12.01), at(k, .42, 12.01), gold);
      tri(at(k, .42, 12.01), at(k + 1, .42, 12.01), [0, 12.01 + UP, 0], 0xffe9a0);
    }
  });
  const X = new Float64Array(RIBBONS.count * N * 3), rest = new Ribbons().at;
  let hung = null;

  // `shape` is the room's word on where they lie (ribbons.mjs RibbonShape).
  // `due`: false on a picture that may show them as they last hung (brisk.mjs). One in a hand is always made.
  return (draw, { now, weather, players, me, seat, still, shape, due = true }) => {
    draw(crown);
    const held = [];
    for (let s = 0; s < Math.max(players.length, seat + 1); s++) {
      const p = s === seat && me ? me : players[s];
      if (p?.alive && p.ribbon?.node) held.push({ ...p.ribbon, to: [p.x, p.y + M.hand, p.z] });
    }
    if (!due && hung && !held.length) return draw(hung, 0, 0, 0, 0, 0, 1, 0, false);
    X.set(shape?.read(now) ?? rest);
    // The body in the picture is ahead of the room's word or behind it, so the
    // free part of its ribbon, which touches nothing, is swung to its hands.
    const hands = new Int32Array(RIBBONS.count).fill(-1);
    for (const { i, node, a, x, y, z, to } of held) {
      const first = i * N * 3, o = first + node * 3, off = to.map((v, j) => v - X[o + j]), far = Math.hypot(...off) > 2.5, from = Math.ceil(a);
      hands[i] = node;
      for (let k = Math.max(1, from); k < N; k++) for (let j = 0; j < 3; j++) {
        const u = node > a ? Math.min(1, (k - a) / (node - a)) : 1, at = first + k * 3 + j;
        if (far) X[at] = k <= node ? [x, y, z][j] + (to[j] - [x, y, z][j]) * u : to[j] - (j === 1 ? (k - node) * RIBBON_LINK : 0);
        else X[at] += off[j] * u;
      }
      for (let k = node; k < N; k++) X[first + k * 3 + 1] = Math.max(RIBBONS.thick, X[first + k * 3 + 1]);
    }
    // The wind over them, never quite still. It moves the air they are in, not
    // each of them, so two that cross stay across each other. None at the pole, at a hand or on the ground.
    if (!still) {
      const t = now / 1000, blow = heading(weather), speed = 2.6 + (weather?.wind || 0) + Math.max(0, (weather?.gust || 0) - (weather?.wind || 0)) * (.5 + .5 * Math.sin(t * .73) * Math.sin(t * .31 + 1));
      const size = Math.min(.5, speed * .07);
      for (let o = 0; o < X.length; o += 3) {
        const x = X[o], y = X[o + 1], z = X[o + 2];
        let much = size * ease((Math.hypot(x, z) - .45) / 2) * ease(y / 1.5);
        for (const { to } of held) much *= ease(Math.hypot(x - to[0], y - to[1], z - to[2]) / 4);
        if (much < .002) continue;
        const along = much * (.5 + .5 * Math.sin(t * .8 + x * .4 + z * .5 - y * .3)), over = much * .45 * Math.sin(t * 2.3 - y * .8 + x * .6 - z * .4);
        X[o] += blow.x * along - blow.z * over; X[o + 2] += blow.z * along + blow.x * over;
      }
    }
    const cloth = model(({ quad }) => {
      for (let i = 0; i < RIBBONS.count; i++) {
        // A smooth line through the middle of each link, cutting the corners between them.
        const node = k => { const o = (i * N + k) * 3; return [X[o], X[o + 1], X[o + 2]]; }, line = [node(0)];
        for (let k = 1; k < N - 1; k++) {
          const p = node(k - 1), q = node(k), n = node(k + 1);
          line.push(p.map((v, j) => (v + q[j]) / 2), k === hands[i] ? q : q.map((v, j) => v * .75 + (p[j] + n[j]) / 8));
        }
        line.push(node(N - 1));
        // Flat to the pole where it is on it, and turning over slowly down the rest.
        const edge = k => {
          const a = line[Math.max(0, k - 1)], b = line[Math.min(line.length - 1, k + 1)], p = line[k], d = [b[0] - a[0], b[1] - a[1], b[2] - a[2]];
          const r = Math.hypot(p[0], p[2]) || 1, on = ease((.8 - r) / .4), roll = k * .21 + i + (still ? 0 : Math.sin(now / 770 + i) * .3 * (1 - on));
          const f = [Math.cos(roll) * (1 - on) + p[0] / r * on, .2 * (1 - on), Math.sin(roll) * (1 - on) + p[2] / r * on];
          const n = [d[1] * f[2] - d[2] * f[1], d[2] * f[0] - d[0] * f[2], d[0] * f[1] - d[1] * f[0]], s = WIDE / (Math.hypot(...n) || 1);
          return [p.map((v, j) => v + n[j] * s), p.map((v, j) => v - n[j] * s), tint(INKS[i], .74 + .26 * Math.abs(Math.sin(roll)))];
        };
        let was = edge(0);
        for (let k = 1; k < line.length; k++) {
          const is = edge(k);
          quad(was[0], was[1], is[1], is[0], [was[2], was[2], is[2], is[2]]);
          was = is;
        }
      }
    });
    draw(hung = cloth, 0, 0, 0, 0, 0, 1, 0, false);
  };
}
