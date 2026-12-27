// ✂️ How a taped game is cut into a video (game.mjs): where it starts, the
// player's own body sixty times a second with its lurches evened out, when the
// view steps back, the words laid over it and the card at the end. All of it
// is read off the tape; nothing here draws or records.
import { deflateSync, crc32 } from 'node:zlib';
import { HALLS } from '../zombie-loop.mjs';
import { shadowed } from './overlay.mjs';

const HZ = 60, PAPER = [244, 241, 234], PINK = [255, 50, 150], LIME = [166, 255, 58];
const OUT = .9 * HZ; // ticks the wrist's camera takes to fly out: a shot is asked for this long before it is wanted
const swing = (a, b) => (b - a + 540) % 360 - 180; // the short way round from a to b, in degrees

// 🧍 The body in `seat`, one entry a tick from the tape's first frame. The tape
// has every other tick: the one between is its `mid` (tapes.mjs), or halfway.
// `yaw` runs on past 360 so it can be drawn through. `cut` marks a tick the
// body did not travel to (a new life, a door's far side).
export function ownBody(tape, seat) {
  const own = [];
  let yaw = tape[0].players[seat].yaw;
  const put = (at, p, real, life) => { yaw += swing(yaw, p.yaw); own[at] = { x: p.x, y: p.y, z: p.z, yaw, pitch: p.pitch, real, life }; };
  tape.forEach((f, i) => {
    const a = tape[i - 1]?.players[seat], b = f.players[seat], at = f.tick - tape[0].tick, life = `${b.life}${b.alive}`;
    if (a && f.tick - tape[i - 1].tick === 2) {
      const m = f.mid?.[seat], far = Math.hypot(b.x - a.x, b.z - a.z) > 2;
      if (m) put(at - 1, { x: m[0], y: m[1], z: m[2], yaw: m[3], pitch: m[4] }, true, life);
      else put(at - 1, far ? a : { x: (a.x + b.x) / 2, y: (a.y + b.y) / 2, z: (a.z + b.z) / 2, yaw: a.yaw + swing(a.yaw, b.yaw) / 2, pitch: (a.pitch + b.pitch) / 2 }, false, far ? own[at - 2].life : life);
    }
    put(at, b, true, life);
  });
  for (let i = 0; i < own.length; i++) own[i] ||= { ...own[i - 1], real: false }; // (a tape with a gap in it)
  own.forEach((p, i) => { const was = own[i - 1]; p.cut = !!was && (was.life !== p.life || Math.hypot(p.x - was.x, p.z - was.z) > 1); });
  return own;
}

// 🫨 A player's inputs reach the room in clumps, so on the tape the body stands
// a moment and then covers the ground at once. Its path over the floor is
// blurred a fifteenth of a second each way, never across a cut. Height and
// the look are left as they were: a landing and an aim are exact.
export function evened(own, sigma = 4) {
  const reach = sigma * 3, weight = Array.from({ length: reach + 1 }, (_, d) => Math.exp(-d * d / (2 * sigma * sigma)));
  let from = 0;
  return own.map((p, i) => {
    if (p.cut) from = i;
    let to = i; while (to + 1 < own.length && to - i < reach && !own[to + 1].cut) to++;
    let x = 0, z = 0, sum = 0;
    for (let k = Math.max(from, i - reach); k <= to; k++) { const w = weight[Math.abs(k - i)]; x += own[k].x * w; z += own[k].z * w; sum += w; }
    return { ...p, x: x / sum, z: z / sum };
  });
}
// The fastest the body crosses the floor from one tick to the next, in m/s (for saying what evening did).
export const topSpeed = own => own.reduce((most, p, i) => i && !p.cut ? Math.max(most, Math.hypot(p.x - own[i - 1].x, p.z - own[i - 1].z) * HZ) : most, 0);

// 🎬 The cut: ticks are counted from the tape's first frame.
//   start     a second and a half before the player first moves or turns
//   shots     [from, to, metres]: the view behind the body that long (the wrist's camera, which takes most of a second to get there)
//   titles    [{ at, title, sub }]: a room's name as it is entered
//   slow      [from, to] round the last kill, or null
//   card      { title, lines } for the end
export function cutOf(tape, seat, { handle = 'player', room = '' } = {}) {
  const t0 = tape[0].tick, me = f => f.players[seat], still = me(tape[0]);
  const moved = tape.find(f => Math.hypot(me(f).x - still.x, me(f).z - still.z) > .3 || Math.abs(swing(still.yaw, me(f).yaw)) > 3) || tape[0];
  const start = Math.max(0, moved.tick - t0 - 1.5 * HZ);
  const place = room.split('-')[0].toUpperCase() || 'RAX';

  const titles = [{ at: start + .4 * HZ, title: place, sub: '@' + handle }], shots = [];
  let space = tape[0].survival?.space, won = null;
  for (const f of tape) {
    const s = f.survival;
    if (!s) continue;
    if (s.phase === 'won') won ??= f.tick - t0;
    if (s.space === space) continue;
    space = s.space;
    const stage = Math.ceil(space / 2), at = f.tick - t0;
    if (space % 2 && stage > 1 && HALLS[stage - 2] && at > start) {
      titles.push({ at, title: HALLS[stage - 2].toUpperCase(), sub: `wave ${stage} of ${s.total}` });
      shots.push([at - OUT, at + 2.6 * HZ, 6]);
    }
  }

  // Kills: each zombie the player burst, once (an event rides several frames).
  const kills = new Map();
  for (const f of tape) for (const e of f.events || []) if (e.type === 'gib' && e.zombie && e.attacker === seat) kills.set(e.id, e.tick - t0);
  const when = [...kills.values()].sort((a, b) => a - b), last = when.at(-1);
  for (let i = 0; i < when.length; i++) {
    let n = 1; while (when[i + n] - when[i] <= 8) n++;
    // (Not over a room's name, not twice in four seconds, and not the last kill, which is slowed instead.)
    if (n >= 2 && when[i + n - 1] !== last && !shots.some(([a, b]) => when[i] > a - 4 * HZ && when[i] < b + 4 * HZ)) shots.push([when[i] - OUT - .3 * HZ, when[i + n - 1] + 1.4 * HZ, 5]);
    i += n - 1;
  }
  shots.sort((a, b) => a[0] - b[0]);
  const slow = last > start ? [last - .45 * HZ, Math.min(tape.at(-1).tick - t0, last + .7 * HZ)] : null;

  const end = tape.at(-1), stats = end.survival, seconds = Math.round(((won ?? end.tick - t0) - (moved.tick - t0)) / HZ);
  const deaths = (me(end).deaths || 0) - (still.deaths || 0);
  const card = { title: won != null ? place + ' CLEARED' : stats ? `${place} WAVE ${stats.wave}` : place,
    lines: ['@' + handle, [stats && `${stats.kills ?? when.length} kills`, `${deaths} ${deaths === 1 ? 'death' : 'deaths'}`, `${Math.floor(seconds / 60)}:${String(seconds % 60).padStart(2, '0')}`].filter(Boolean).join('   ')] };
  return { start, shots, titles, slow, card, kills: when.length, won: won != null };
}

// 🖼️ Words as a PNG with a clear ground, to lay over the take. `paint(rect, u)`
// draws with overlay.mjs's rect; u is one pixel of the font at this size.
export function wordsPNG(W, H, paint) {
  const px = new Uint8ClampedArray(W * H * 4);
  const rect = (x, y, w, h, [r, g, b], alpha = 1) => {
    const x0 = Math.max(0, Math.round(x)), y0 = Math.max(0, Math.round(y)), x1 = Math.min(W, Math.round(x + w)), y1 = Math.min(H, Math.round(y + h));
    for (let row = y0; row < y1; row++) for (let col = x0, at = (row * W + x0) * 4; col < x1; col++, at += 4) {
      const under = px[at + 3] / 255, out = alpha + under * (1 - alpha);
      px[at] = (r * alpha + px[at] * under * (1 - alpha)) / out; px[at + 1] = (g * alpha + px[at + 1] * under * (1 - alpha)) / out; px[at + 2] = (b * alpha + px[at + 2] * under * (1 - alpha)) / out;
      px[at + 3] = out * 255;
    }
  };
  paint(rect, Math.max(1, Math.round(Math.min(W, H) / 360)));
  const rows = Buffer.alloc((W * 4 + 1) * H);
  for (let y = 0; y < H; y++) rows.set(px.subarray(y * W * 4, (y + 1) * W * 4), y * (W * 4 + 1) + 1);
  const chunk = (type, data) => { const body = Buffer.concat([Buffer.from(type), data]), out = Buffer.alloc(body.length + 8); out.writeUInt32BE(data.length); body.copy(out, 4); out.writeUInt32BE(crc32(body), body.length + 4); return out; };
  const head = Buffer.alloc(13); head.writeUInt32BE(W); head.writeUInt32BE(H, 4); head.set([8, 6, 0, 0, 0], 8);
  return Buffer.concat([Buffer.from([137, 80, 78, 71, 13, 10, 26, 10]), chunk('IHDR', head), chunk('IDAT', deflateSync(rows)), chunk('IEND', Buffer.alloc(0))]);
}
// A room's name across the top, clear of the gun and the crosshair, and the end's card over a darkened picture.
export const titlePNG = (W, H, { title, sub }) => wordsPNG(W, H, (rect, u) => {
  const size = Math.min(u * 4, Math.floor(W * .7 / (title.length * 6)));
  shadowed(rect, title, W / 2, H * .13, size, PINK);
  if (sub) shadowed(rect, sub, W / 2, H * .13 + size * 13, u * 1.5, PAPER);
});
export const cardPNG = (W, H, { title, lines }) => wordsPNG(W, H, (rect, u) => {
  rect(0, 0, W, H, [8, 9, 14], .62);
  const size = Math.min(u * 5, Math.floor(W * .82 / (title.length * 6)));
  shadowed(rect, title, W / 2, H * .3, size, PINK);
  lines.forEach((line, i) => shadowed(rect, line, W / 2, H * .3 + size * 15 + i * u * 2 * 16, u * 2, i ? PAPER : LIME));
  shadowed(rect, 'rax.ac', W / 2, H * .86, u * 1.5, PAPER, .7);
});
