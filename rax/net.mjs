import { clamp, move, HZ, WORLD, MAX_HALF } from './world.mjs';
import { spraySettings } from './skate-bowl.mjs';
import { MAX_FOCUS_ZOOM } from './screen-lod.mjs';
import { boardType } from './monowheel.mjs';
import { voyage } from './bowl-ship.mjs';
import { fly } from './times.mjs';

// The same controls survive a live switch in the room and in local prediction.
// Drop still pulls the rescue rope when a swimmer goes over the rail.
export function bowlMovement({seq, fwd, right, yaw, pitch, buttons, jumpPressed, posturePress, rag,
  freeWalk, outside, focusZoom, dashPressed, sit, drop, barDrop, rcDrive, snow, use, repeatUse, sight, lock, to}, ice) {
  return {seq, fwd, right, yaw, pitch, buttons, jumpPressed, posturePress, ...(to && {to}),
    freeWalk, outside, focusZoom, dashPressed, sit, drop, ...(snow===true && {snow:true}), ...(barDrop===true && {barDrop:true}),
    ...(rag===true && {rag:true}), ...(rcDrive===true && {rcDrive:true}),
    // 🧊 On the ice a hand may also stroke the cat, and fire the one gun there is (beretta.mjs).
    ...(ice===true && use && {use, ...(repeatUse && {repeatUse}), ...(sight && {sight}), ...(lock && {lock})})};
}

// Only input crosses the authority boundary: never client positions, damage or dt.
export function command(raw) {
  if (
    !raw ||
    !Number.isSafeInteger(raw.seq) ||
    raw.seq < 1 ||
    !['fwd', 'right', 'yaw', 'pitch'].every((k) => Number.isFinite(raw[k]))
  )
    return null;
  const buttons = Number.isInteger(raw.buttons) && raw.buttons >= 0 && raw.buttons <= 3 ? raw.buttons : 0;
  return {
    seq: raw.seq,
    fwd: clamp(raw.fwd, -1, 1),
    right: clamp(raw.right, -1, 1),
    yaw: ((raw.yaw % 360) + 360) % 360,
    pitch: clamp(raw.pitch, -85, 85),
    ...(raw.freeWalk === true ? { freeWalk: true } : {}),
    ...(raw.outside === true ? { outside: true } : {}),
    ...(Number.isFinite(raw.focusZoom) && raw.focusZoom > 1.05 &&
      { focusZoom: Math.min(raw.focusZoom, MAX_FOCUS_ZOOM) }),
    ...(Number.isFinite(raw.aimRaise) && raw.aimRaise > 0 && { aimRaise: clamp(raw.aimRaise, 0, 1) }),
    buttons,
    ...(raw.rcDrive === true && {rcDrive:true}),
    ...(raw.rag === true ? { rag: true } : {}),
    ...(raw.dashPressed === true ? { dashPressed: true } : {}),
    ...(raw.posturePress === true ? { posturePress:true } : {}),
    ...((buttons & 1) && typeof raw.jumpPressed === 'boolean' ? { jumpPressed: raw.jumpPressed } : {}),
    fire: raw.fire === true,
    ...(raw.kick === true ? {kick:true} : {}),
    ...(Number.isInteger(raw.punch) && raw.punch >= 1 && raw.punch <= 3 ? { punch: raw.punch } : {}),
    ...(raw.snow === true ? {snow:true} : {}), // ❄️ a snowball, in the holiday bowl (snowball.mjs)
    ...(Array.isArray(raw.to) && raw.to.length === 2 && raw.to.every(v => Number.isFinite(v) && Math.abs(v) < 1e4) && { to: [raw.to[0], raw.to[1]] }), // ✖️ a place to land, in the tower (times.mjs fly)
    use: raw.use === true,
    // A reference to a rival's published movement step, never a position.
    ...(raw.use === true && Number.isSafeInteger(raw.saberStep) && raw.saberStep >= 0 && {saberStep:raw.saberStep}),
    ...(raw.use === true && typeof raw.stageScheme === 'string' ? {stageScheme:raw.stageScheme.slice(0,32)} : {}),
    ...(raw.use === true && raw.repeatUse === true ? { repeatUse: true } : {}),
    ...((raw.use === true || raw.drop === true) && raw.sight && ['x', 'y', 'z'].every(k => Number.isFinite(raw.sight[k]) && Math.abs(raw.sight[k]) < 1e7)
      ? { sight: { x: raw.sight.x, y: raw.sight.y, z: raw.sight.z } } : {}),
    ...((raw.use === true || raw.drop === true) && typeof raw.lock === 'string' && /^(?:(?:head|bot|eye|zombie|soldier|balloon):[a-zA-Z0-9-]{1,32}|flower:(?:left|top|right|face|stem))$/.test(raw.lock) ? { lock: raw.lock } : {}),
    ...(raw.use === true && raw.nadeThrow === true ? {nadeThrow:true} : {}),
    ...(raw.nadePull === true ? {nadePull:true} : {}),
    drop: raw.drop === true,
    ...(raw.barDrop === true && {barDrop:true}),
    duck: raw.duck === true,
    ...(raw.sit === true ? { sit: true } : {}),
    bike: raw.bike === true, // Mount or leave a board or boat.
    ...(raw.push === true ? { push: true } : {}), // 🛹 a foot push on the skateboard (skateboard.mjs)
    ...(raw.flip === true ? { flip: true } : {}), // 🛹 a kickflip, in the air
    ...(Number.isInteger(raw.raxRadio) && raw.raxRadio >= 0 && raw.raxRadio <= 100 ? { raxRadio: raw.raxRadio } : {}),
    ...(Number.isInteger(raw.loud) && raw.loud >= 0 && raw.loud <= 100 ? { loud: raw.loud } : {}), // 🎧 how loud a wearer's radio is in their ears (phones.mjs)
    chalk:
      raw.chalk && ['x', 'y', 'z'].every((k) => Number.isFinite(raw.chalk[k]))
        ? { x: clamp(raw.chalk.x, -MAX_HALF, MAX_HALF), y: clamp(raw.chalk.y, 0, 30), z: clamp(raw.chalk.z, -MAX_HALF, MAX_HALF),
            ...(raw.chalk.air === true ? {air:true} : {}),
            ...spraySettings(raw.chalk),
            ...(Number.isFinite(raw.chalk.pressure) ? {pressure: clamp(raw.chalk.pressure, 0, 1)} : {}) }
        : null,
  };
}

// 🛸 A body's device, out behind it (device.mjs; 2026-12-06, @jeffrey: "the drone / 3rd person camera are personified / actualized"): the one thing a seated page says of where its camera is, so the room can draw it. It is for the eye only, so it is held to its own body: a number that is not one is refused, and a place farther than the leash from the head is brought in along its line to the leash. The boom is 14 m at its longest and trails 3 m behind a fall; the server's head is a round trip behind the page's.
// `DEVICE_REBUILD_MS`: shot down, how long before it can go out again (a free drone is back in two seconds; this costs its body the camera, so it is longer). `DEVICE_BOX`: what a round meets, about its rotors' span as it is drawn.
export const DEVICE_LEASH = 20, DEVICE_EVERY_MS = 60, DEVICE_FRESH_MS = 1500, DEVICE_REBUILD_MS = 6000, DEVICE_GAP = 0.4; // (the gap is wider than its box: what a round meets is never in the wall)
export const DEVICE_BOX = { half: 0.34, tall: 0.16 };
export const deviceBox = (d) => ({ xMin: d.x - DEVICE_BOX.half, xMax: d.x + DEVICE_BOX.half, yMin: d.y - DEVICE_BOX.tall, yMax: d.y + DEVICE_BOX.tall, zMin: d.z - DEVICE_BOX.half, zMax: d.z + DEVICE_BOX.half });
// Its own page's camera looks through walls; the device everyone else sees, and a round meets, does not go into them. From its body's head toward the place told it stops `gap` short of the first solid between. `meet(origin, dir, max)`: how far along a ray the room's first surface is, or nothing (match.mjs firstSurface). With the wall nearer than twice the gap it stands half way to it: never in the wall, never in the head.
export function deviceStop(head, at, meet, gap = DEVICE_GAP) {
  const d = { x: at.x - head.x, y: at.y - head.y, z: at.z - head.z }, far = Math.hypot(d.x, d.y, d.z);
  if (!(far > 1e-6)) return at;
  const dir = { x: d.x / far, y: d.y / far, z: d.z / far }, first = meet(head, dir, far);
  if (!(first < far)) return at;
  const t = Math.max(first - gap, first / 2), r = (n) => Math.round(n * 100) / 100;
  return { ...at, x: r(head.x + dir.x * t), y: r(head.y + dir.y * t), z: r(head.z + dir.z * t), stopped: true };
}
export function devicePose(raw, head, leash = DEVICE_LEASH) {
  if (!raw || !head || ![raw.x, raw.y, raw.z, raw.yaw, raw.pitch, head.x, head.y, head.z].every(Number.isFinite)) return null;
  const d = [raw.x - head.x, raw.y - head.y, raw.z - head.z], far = Math.hypot(...d), k = far > leash ? leash / far : 1;
  if (!Number.isFinite(k)) return null; // (a number too big to measure)
  const r = (n) => Math.round(n * 100) / 100;
  return { x: r(head.x + d[0] * k), y: r(head.y + d[1] * k), z: r(head.z + d[2] * k), yaw: r(((raw.yaw % 360) + 360) % 360), pitch: r(clamp(raw.pitch, -90, 90)) };
}

// 🪑 The idle seat's rule, kept once for the room and the page (2026-12-06, @jeffrey: "the 'move your stick to stay' is weird / it should follow the server idle rules"). The room lets a seat go SEAT_IDLE_MS after the last sign of a hand on it (room.mjs `expireIdleSeats`): a command that does something (match.mjs `input`), or the page's word that a control is held ('seat-active'). The page keeps the time of the last such thing it sent and counts the last SEAT_WARN_MS down to that same moment (client.mjs `seatActiveAt`, pair-desk.mjs). The FF1 had a rule of its own before: thirty seconds of a still pad.
export const SEAT_IDLE_MS = 180000, SEAT_WARN_MS = 10000;
export const commandActive = c => !!(c && (c.fwd || c.right || c.to || c.buttons || c.fire || c.use || c.snow || c.drop || c.barDrop || c.punch || c.kick || c.bike));
// The whole seconds left to show, or 0: outside the warning, and with no seat (`lastAt` is not a number).
export function seatIdleSeconds(lastAt, now) {
  if (!Number.isFinite(lastAt)) return 0;
  const left = Math.ceil((lastAt + SEAT_IDLE_MS - now) / 1000);
  return left > 0 && left <= SEAT_WARN_MS / 1000 ? left : 0;
}

// A movement datagram's epoch identifies the connection. Only a full
// snapshot carries the room clock that drives the sea and the bowl.
export function roomTimeAtTick(snapshot, tick) {
  return snapshot.epoch + (tick - snapshot.tick) * 1000 / HZ;
}

export function movementCorrection(state, snapshot) {
  return { ...state, epoch: roomTimeAtTick(snapshot, state.tick) };
}

export function reconcile(authority, pending, ack, objects = [], tick = 0, fixed = [], flat = false, open = null, half = WORLD, bikeFor, trampoline, riders = [], epoch, focused=false, trampBowl) {
  const remaining = pending.filter((c) => c.seq > ack);
  return {
    player: remaining.reduce((p, c, i) => {
      const stepTick = tick + i + 1;
      const walls = typeof fixed === 'function' ? fixed(stepTick) : fixed;
      const seconds = epoch/1000 + (i+1)/HZ;
      if (p.times) return fly(p, c); // ✖️ (in the tower a body is flown by the tower's own step: times.mjs)
      const next = move(p, c, objects, stepTick / HZ, walls, flat, open, half, c.bike && !p.bike ? bikeFor?.(p) : undefined, trampoline, focused && Number.isFinite(seconds) ? voyage(seconds,focused) : seconds, trampBowl);
      trampoline?.step(riders, 1/HZ, next);
      trampBowl?.step(riders, 1/HZ, next);
      return next;
    }, {
      ...authority,
    }),
    pending: remaining,
  };
}

// `ahead`: ticks the picture has run past the newest snapshot (the wire went
// quiet: SnapshotClock.ahead). The walk is carried on along its last heading
// for that long, across the ground only, so a late packet is a body still
// walking, not one stopped and then thrown forward.
const GUESS_SPEED = 12 / 60; // metres a tick: nobody is guessed faster than a sprint
// `own`: `tick` counts the body's own steps (snapshot `moves`), not the
// server's ticks: the timeline a watched body is even on (presentation.mjs SeatClocks).
// (`carry`: for a replay. Between a body's last living step and the one it died on it is carried on at the speed it had, as far as where it died: it was held still for that step and then set down, and at the end of a fall, a metre a tick, that was a stop and a skip.)
export function interpolate(history, tick, seat, ahead = 0, own = false, carry = false) {
  if (!history.length) return null;
  const key = own ? (s) => s.moves?.[seat] ?? 0 : (s) => s.tick;
  if (ahead > 0 && history.length > 1 && tick >= key(history.at(-1))) {
    // (In its own steps the newest snapshots may all be the same step: the one before is the last that differs.)
    const b = history.at(-1);
    let j = history.length - 2;
    while (own && j > 0 && key(history[j]) >= key(b)) j--;
    const a = history[j];
    const p = a.players[seat], q = b.players[seat];
    const ticks = key(b) - key(a);
    if (p && q && p.life === q.life && q.alive && p.alive) {
      // A late input batch can advance more than six steps. A long hold can
      // fill the entire track with the same step. In both cases the last
      // reported velocity is a better tangent than a stale position pair.
      const measured = ticks > 0 && ticks <= 6;
      if (!measured && !(own && (ticks > 6 || (ticks === 0 && history.length >= TRACK)) &&
          Number.isFinite(q.vx) && Number.isFinite(q.vz))) return q;
      let vx = measured ? (q.x - p.x) / ticks : q.vx / HZ;
      let vz = measured ? (q.z - p.z) / ticks : q.vz / HZ;
      const speed = Math.hypot(vx, vz);
      if (speed > GUESS_SPEED) { vx *= GUESS_SPEED / speed; vz *= GUESS_SPEED / speed; }
      return { ...q, x: q.x + vx * ahead, z: q.z + vz * ahead };
    }
    return q || p;
  }
  // The pair around `tick`, found from the newest back (a seat's steps start
  // again with a new body in it: only the run that leads to now is read).
  let i = history.length - 1;
  while (i > 0 && key(history[i - 1]) >= tick && key(history[i - 1]) <= key(history[i])) i--;
  const b = history[i], a = i > 0 && key(history[i - 1]) <= key(b) ? history[i - 1] : b;
  const p = a.players[seat],
    q = b.players[seat];
  if (!p || !q) return q || p;
  if (p.life !== q.life || p.alive !== q.alive) {
    if (carry && p.alive && !q.alive && p.life === q.life && tick < key(b) && i > 1 && a !== b) {
      const o = history[i - 2].players[seat], steps = key(a) - key(history[i - 2]);
      if (o?.alive && o.life === p.life && steps > 0 && steps <= 6) {
        const k = clamp(tick - key(a), 0, key(b) - key(a)) / steps, on = (c) => p[c] + (p[c] - o[c]) * k;
        return { ...p, x: on('x'), y: p.y >= q.y ? Math.max(q.y, on('y')) : Math.min(q.y, on('y')), z: on('z') };
      }
    }
    return tick < key(b) ? p : q;
  }
  const t = key(a) === key(b) ? 0 : clamp((tick - key(a)) / (key(b) - key(a)), 0, 1);
  return blendPose(p, q, t);
}

function blendPose(p, q, t) {
  const out = { ...q };
  if (p.highBar && q.highBar) {
    out.highBar={...q.highBar,tuck:(p.highBar.tuck || 0)*(1-t)+(q.highBar.tuck || 0)*t,
      tap:(p.highBar.tap || 0)*(1-t)+(q.highBar.tap || 0)*t,
      speed:p.highBar.speed*(1-t)+q.highBar.speed*t}; // (the body's whip reads it each frame: high-bar-view.mjs barFlow)
  }
  if (p.aimRaise || q.aimRaise) out.aimRaise = (p.aimRaise || 0) * (1 - t) + (q.aimRaise || 0) * t;
  for (const key of ['x', 'y', 'z', 'pitch']) out[key] = p[key] + (q[key] - p[key]) * t;
  if (p.layoutT || q.layoutT) out.layoutT = (p.layoutT || 0)*(1-t) + (q.layoutT || 0)*t;
  if (p.ragAmount || q.ragAmount)
    out.ragAmount = (p.ragAmount || 0) * (1 - t) + (q.ragAmount || 0) * t;
  const turn = ((q.yaw - p.yaw + 540) % 360) - 180;
  out.yaw = p.yaw + turn * t;
  if (p.footTrick && p.footTrick === q.footTrick && p.footStartSeq === q.footStartSeq && Number.isFinite(p.footFrames) && Number.isFinite(q.footFrames)) {
    out.footFrames = p.footFrames + (q.footFrames - p.footFrames) * t;
  }
  if (p.bike && q.bike && (p.bikeTurn || q.bikeTurn)) {
    const before = p.bikeTurn || 0, after = q.bikeTurn || 0;
    const delta = ((after - before) % 360 + 540) % 360 - 180;
    out.bikeTurn = before + delta * t;
  }
  return out;
}

// Tapes are ordered by room tick. All seats and world objects share this
// lookup. Keep the preceding player sample at an exact tick, as interpolate
// does for seats appearing/disappearing or yaw passing through 360 degrees.
export function tapeFrame(history, tick, whole = true) {
  if (!history.length) return null;
  let lo = 0, hi = history.length;
  while (lo < hi) {
    const mid = (lo + hi) >>> 1;
    if (history[mid].tick < tick) lo = mid + 1;
    else hi = mid;
  }
  const b = history[Math.min(lo, history.length - 1)];
  const a = history[Math.max(0, Math.min(lo, history.length - 1) - 1)];
  const t = b.tick === a.tick ? 0 : clamp((tick - a.tick) / (b.tick - a.tick), 0, 1);
  // Object state changes on the tick itself, including repeated snapshots.
  while (lo < history.length && history[lo].tick === tick) lo++;
  const snap = history[Math.max(0, lo - 1)], next = history[lo];
  const players = whole && Array.from({ length: snap.players?.length || 0 }, (_, i) => {
    const p = a.players?.[i], q = b.players?.[i];
    if (!p || !q) return q || p;
    if (p.life !== q.life || p.alive !== q.alive) return tick < b.tick ? p : q;
    return blendPose(p, q, t);
  });
  return { snap, next, players };
}

// Walk back only through the current run of loose poses. Never blend a
// pickup, a return home (>1 m/tick), or across a gap in the room clock.
function loosePose(history, tick, latest, find, distance) {
  let b = latest, end = history.at(-1).tick;
  for (let i = history.length - 2; i >= 0; i--) {
    const snap = history[i], span = end - snap.tick;
    const a = find(snap);
    if (!a || span < 0 || span > 6) break;
    if (!span) continue; // Keep the last update for a repeated tick.
    if (distance(a,b) > span) break;
    if (snap.tick <= tick) return [a, b, (tick - snap.tick) / span];
    b = a;
    end = snap.tick;
  }
  // Playback still precedes the release. Hold its first loose pose.
  return [b, b, 0];
}

const looseSkateboard = row => row[5] < 0 && boardType(row) === 'skateboard';
const boardDistance = (a,b) => Math.hypot(b[1]-a[1], b[2]-a[2], b[3]-a[3]);
export function sampleSkateboards(history, tick) {
  const latest = history.at(-1);
  const bikes = latest?.bikes;
  if (!bikes?.some(looseSkateboard) || tick >= latest.tick) return bikes;
  return bikes.map(row => {
    if (!looseSkateboard(row)) return row;
    const [a,b,t] = loosePose(history, tick, row,
      snap => snap.bikes?.find(r => r[0] === row[0] && r[5] < 0), boardDistance);
    if (a === row) return row;
    const pose = row.slice();
    for (let j = 1; j <= 3; j++) pose[j] = a[j] + (b[j] - a[j]) * t;
    pose[4] = a[4] + (((b[4] - a[4]) % 360 + 540) % 360 - 180) * t;
    return pose;
  });
}

export const waveArt = it => (it.kind === 'spraypaint' && it.id.startsWith('spray-wave-')) ||
  (it.kind === 'chalk' && it.id.startsWith('chalk-wave-'));
const looseWaveItem = it => (waveArt(it) || it.kind === 'skimboard') && it.holder < 0 && !it.away;
const itemDistance = (a,b) => Math.hypot(b.x-a.x, b.y-a.y, b.z-a.z);
export function sampleWaveItems(history, tick, items = history.at(-1)?.items) {
  if (!items?.some(looseWaveItem) || tick >= history.at(-1)?.tick) return items;
  return items.map(it => {
    if (!looseWaveItem(it)) return it;
    const [a,b,t] = loosePose(history, tick, it,
      snap => snap.items?.find(o => o.id === it.id && looseWaveItem(o)), itemDistance);
    if (a === it) return it;
    return { ...it, x: a.x+(b.x-a.x)*t, y: a.y+(b.y-a.y)*t, z: a.z+(b.z-a.z)*t };
  });
}

// Render envelope and string on the same clock. Spawns and pops take effect
// immediately, even when interpolation is a few ticks behind the server.
export function sampleBalloons(history, tick) {
  const latest = history.at(-1)?.balloons;
  if (!latest?.length) return latest;
  const { snap, next } = tapeFrame(history, tick, false);
  if (!next || !snap.balloons) return latest;
  const t = clamp((tick - snap.tick) / (next.tick - snap.tick), 0, 1);
  const mix = (a, b) => a + (b - a) * t;
  return latest.map(balloon => {
    const a = snap.balloons.find(b => b.id === balloon.id);
    const b = next.balloons?.find(b => b.id === balloon.id);
    if (!a || !b || a.rope.length !== b.rope.length) return balloon;
    return {
      ...balloon, x: mix(a.x, b.x), y: mix(a.y, b.y), z: mix(a.z, b.z),
      r: mix(a.r, b.r), squash: mix(a.squash || 0, b.squash || 0),
      rope: a.rope.map((joint, i) => joint.map((v, j) => mix(v, b.rope[i][j]))),
    };
  });
}

// 📡 The others, by datagram (2026-12-09, @jeffrey: "and we are using the
// unordered datagrams now right?"). The socket keeps its order, so one lost
// packet holds every snapshot behind it until it is sent again, and everyone
// else stops and then leaps. Each tick the room also says where the others
// are on the datagram lane (movement-channel.mjs), which nothing holds up: a
// row a body, [seat, step, x, y, z, vx, vy, vz, yaw, pitch, crouch, flags,
// life], flags 1 on the ground and 2 alive. Whichever lane brings a tick first
// is the one drawn, and the socket's word still replaces it (it has the rest
// of the body). A packed row is 35 bytes. The lane's budget is 24 KiB a
// second (lith/rax-movement-peer.mjs), so only the nearest few go.
export const BODY_ROWS = 8;
const BODY_FIELDS = 13, rounded = (n, d) => Math.round((n || 0) * d) / d;
export function bodyRows(state) {
  const rows = [];
  for (const [seat, p] of state.players.entries())
    if (p) rows.push([seat, state.moves?.[seat] || 0, rounded(p.x, 1000), rounded(p.y, 1000), rounded(p.z, 1000),
      rounded(p.vx, 100), rounded(p.vy, 100), rounded(p.vz, 100), rounded(p.yaw, 10), rounded(p.pitch, 10),
      rounded(p.crouchT, 100), (p.onGround ? 1 : 0) | (p.alive ? 2 : 0), p.life || 0]);
  return rows;
}
// The rows one viewer is sent: never its own body, and the nearest of the rest to `at`.
export function bodyRowsFor(rows, seat, at) {
  const others = rows.filter((row) => row[0] !== seat);
  if (others.length <= BODY_ROWS || !Number.isFinite(at?.x) || !Number.isFinite(at?.z)) return others.slice(0, BODY_ROWS);
  const far = (row) => (row[2] - at.x) ** 2 + (row[4] - at.z) ** 2;
  return others.sort((a, b) => far(a) - far(b)).slice(0, BODY_ROWS);
}
const bodyRow = (row) => Array.isArray(row) && row.length === BODY_FIELDS && row.every(Number.isFinite) &&
  Number.isInteger(row[0]) && row[0] >= 0 && row[0] < 64;

// ⏱️ Each other body's own track of words, by tick, from either lane: the
// history `interpolate` reads for it (one seat's entries, so a body the
// datagrams leave out is never held back by the ones they carry). A datagram
// only carries a body on: it is new to this page by the socket.
const TRACK = 64;
export class BodyTracks {
  constructor() { this.seats = new Map(); }
  reset() { this.seats.clear(); }
  track(seat) { return this.seats.get(seat); }
  snapshot(data, own) {
    for (const seat of this.seats.keys()) if (seat === own || !data.players[seat]) this.seats.delete(seat);
    data.players.forEach((p, seat) => {
      if (!p || seat === own) return;
      let list = this.seats.get(seat);
      if (!list) this.seats.set(seat, (list = []));
      const entry = { tick: data.tick, moves: { [seat]: data.moves?.[seat] ?? 0 }, players: { [seat]: p } };
      let i = list.length;
      while (i > 0 && list[i - 1].tick > data.tick) i--;
      if (i > 0 && list[i - 1].tick === data.tick) list[i - 1] = entry; // (a datagram brought this tick first)
      else list.splice(i, 0, entry);
      if (list.length > TRACK) list.splice(0, list.length - TRACK);
    });
  }
  // The seats a datagram carried on (an older word than a track has is dropped).
  datagram(tick, rows, own) {
    const heard = [];
    if (!Number.isSafeInteger(tick) || !Array.isArray(rows) || rows.length > 16) return heard;
    for (const row of rows) {
      if (!bodyRow(row) || row[0] === own) continue;
      const seat = row[0], list = this.seats.get(seat), last = list?.at(-1);
      if (!last || tick <= last.tick) continue;
      const p = { ...last.players[seat], x: row[2], y: row[3], z: row[4], vx: row[5], vy: row[6], vz: row[7], yaw: row[8], pitch: row[9],
        crouchT: row[10], onGround: !!(row[11] & 1), alive: !!(row[11] & 2), life: row[12] };
      list.push({ tick, moves: { [seat]: row[1] }, players: { [seat]: p }, datagram: true });
      if (list.length > TRACK) list.shift();
      heard.push([seat, row[1]]);
    }
    return heard;
  }
}
