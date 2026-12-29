// ✖️ Times Tower (2026-12-28, @jeffrey: "modify rax origin to just be a single scheme which will be a version of our tramp multiplication roblox game that uses the cool camera control we have in the roblox game"):
// the one scheme of the origin while it is on (world.mjs TIMES_BOWL). A tower of
// trampolines winds up round the maypole, six to a turn. Each turn is one floor,
// and each floor is one times table. A tramp is one sum with three answers on
// its pads: the right one throws the body up to the next tramp, a wrong one
// is a gib pad (below, `out`) and the body comes back at the bottom of the
// floor. Nobody starts in it (2026-12-28, @jeffrey: "we start normal off the
// main tramp then if we jump on the perspective shift happens … and if we
// fall off to the ground we go back to normal style controls"): a body walks
// the ice as anywhere, is in the tower from the start tramp on, and is out of
// it again on the ice. It is roblox/titles/times-tower brought
// home, at 0.3 m to a stud. There the server alone knew the right pad. Here the
// room and the page work a body's run out alike, from its own `seed`, so the
// page is never a round trip behind its own bounce.
import { CFG, HZ, DT } from './world.mjs';
import { BOWL_TRAMPOLINE } from './trampoline.mjs';

export const TIMES = 'times';
export const COURT = Object.freeze({ floors: 12, each: 6, length: 72, apart: 19.8, rise: 9, top: 1.5, net: 8.1, pad: 2.7, ring: 3.9, out: 4.5 });
const TURN = COURT.each * COURT.rise, EYE = CFG.eyeHeight;
export const FLIGHT = Object.freeze({
  gravity: 27, first: 39, step: 0.3, most: 43.5, idle: 0.3, // never so high that a rider meets the floor above
  steer: 9.6, ease: 7, reach: 27, // a stick's push, how fast it comes on, and the most a touch can carry the landing a second
  press: BOWL_TRAMPOLINE.release, // ticks the cloth carries a body down and up again, as the bowl's mat does
  dip: 1.8, catch: 1.5, edge: 1.2, drop: 54, above: 3.6, // (`drop`: the most a body falls a second, off the tower)
  // 💥 A wrong pad is a gib pad (2026-12-28, @jeffrey: "what if the losing pad is always like a gib pad so you just
  // gib you and watch ur death", then "shouldnt it watch me gib zoom in then jump me to the gib shop"). Seconds the
  // body is watched from overhead, the lens closing on it, before the shop (match.mjs wrongPad).
  out: 4,
});

export const floorOf = id => Math.floor((id - 1) / COURT.each) + 1;
export const stepOf = id => (id - 1) % COURT.each + 1;
export const level = id => COURT.top + id * COURT.rise;
export function centre(id) {
  const turn = id / COURT.each * 2 * Math.PI;
  return { x: Math.sin(turn) * COURT.apart, y: level(id), z: -Math.cos(turn) * COURT.apart };
}
// The start has one pad, on the side it leaves by. The rest have three answers,
// but for the first two tramps, which ask with two: one left, one right.
export const pads = id => id === 0 ? 1 : id <= 2 ? 2 : 3;
export function padAt(id, pad) {
  const c = centre(id);
  if (id === 0) {
    const next = centre(1), dx = next.x - c.x, dz = next.z - c.z, far = Math.hypot(dx, dz);
    return { x: c.x + dx / far * COURT.out, y: c.y, z: c.z + dz / far * COURT.out };
  }
  const turn = pads(id) === 2 ? pad * Math.PI : (pad - 1) / 3 * 2 * Math.PI + Math.PI / 2;
  return { x: c.x + Math.cos(turn) * COURT.ring, y: c.y, z: c.z + Math.sin(turn) * COURT.ring };
}
// → [tramp, pad] under a point, on the floor nearest height `y` (pad 0 is the net), or null.
export function find(x, z, y) {
  for (let column = 0; column < COURT.each; column++) {
    const c = centre(column);
    if (Math.hypot(x - c.x, z - c.z) > COURT.net) continue;
    const id = column + COURT.each * Math.round((y - level(column)) / TURN);
    if (id < 0 || id > COURT.length) return null;
    for (let pad = 1; pad <= pads(id); pad++) {
      const at = padAt(id, pad);
      if (Math.hypot(x - at.x, z - at.z) <= COURT.pad) return [id, pad];
    }
    return [id, 0];
  }
  return null;
}
export const place = id => id > 0 ? `×${floorOf(id)}  ${stepOf(id)}/${COURT.each}` : '';

// A run's own dice: the same throw for the same seed and turn, in the room and on the page.
function dice(seed, turn) {
  let a = (Math.imul(seed | 0, 0x9e3779b1) ^ Math.imul(turn | 0, 0x85ebca6b)) | 0;
  return () => {
    a = a + 0x6d2b79f5 | 0;
    let t = Math.imul(a ^ a >>> 15, 1 | a);
    t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t;
    return ((t ^ t >>> 14) >>> 0) / 4294967296;
  };
}
const whole = (random, a, b) => a + Math.floor(random() * (Math.max(a, b) - a + 1));
// A sum from a floor's own table, further along it the higher up the floor.
export function sum(floor, step, random) {
  const from = 1 + Math.floor((step - 1) * 7 / 5), by = whole(random, from, Math.min(12, from + 4));
  return { line: whole(random, 1, 3) === 1 ? `${by}×${floor}` : `${floor}×${by}`, n: floor * by };
}
// `count` different answers to a sum that comes to n. The wrong ones are the
// slips people make in a times table: the next one along, one off, ten off.
export function answers(n, count, random, by) {
  const near = [n + by, n - by, n + 1, n - 1, n + 10, n + 2 * by], list = [], seen = new Set([n]);
  while (list.length < count - 1) {
    const pick = near.splice(whole(random, 0, near.length - 1), 1)[0];
    if (pick > 0 && !seen.has(pick)) { seen.add(pick); list.push(pick); }
  }
  const right = whole(random, 1, count);
  list.splice(right - 1, 0, n);
  return { answers: list, right };
}
// The next sum for the tramp a run is bound for: never the one just asked, and two answers to begin with.
function ask(t) {
  const floor = floorOf(t.n);
  let turn = t.turn, q;
  do q = sum(floor, stepOf(t.n), dice(t.seed, ++turn)); while (q.line === t.ask?.line);
  return { ...t, turn, ask: { ...q, ...answers(q.n, pads(t.n), dice(t.seed, -turn), floor) } };
}

export const speed = streak => Math.min(FLIGHT.most, FLIGHT.first + FLIGHT.step * streak);
// Up at `v` and down again onto something `rise` higher.
export const flight = (v, rise = 0) => (v + Math.sqrt(Math.max(0, v * v - 2 * FLIGHT.gravity * rise))) / FLIGHT.gravity;
// How far below rest a body landing at this speed carries the cloth.
export const depth = v => Math.max(0.54, Math.min(FLIGHT.dip, v / 51 * FLIGHT.dip));

export const fresh = seed => ({ seed: seed | 0, turn: 0, n: 0, from: 0, streak: 0, best: 0, right: 0, count: 0, calls: 0, steer: [0, 0], drift: [0, 0] });
// Whether a body walking the ice has come to the start tramp: at its rim or over it, and down at its cloth.
export function onStart(p) {
  const c = centre(0);
  return Math.hypot(p.x - c.x, p.z - c.z) < COURT.net && p.y - EYE < c.y + 0.4;
}
// On to the start where the body is, with a run of its own. Its first landing follows at once.
export function enter(p, seed) {
  return { ...p, y: level(0) + EYE + 0.05, vx: 0, vy: Math.min(-2, p.vy || 0), vz: 0, onGround: false, times: fresh(seed) };
}
// Off the tower, on the ice: an ordinary body again.
export function leave(p) {
  const { times, ...body } = p;
  return { ...body, y: EYE, vx: 0, vy: 0, vz: 0, onGround: true };
}
// Where a body is set down in the tower: over a tramp, each seat a little apart.
export function arrive(p, seed, id = 0) {
  const c = centre(id), turn = (p.seat || 0) * 2.4;
  return { ...p, x: c.x + Math.sin(turn) * 1.5, y: c.y + EYE + FLIGHT.above, z: c.z + Math.cos(turn) * 1.5, vx: 0, vy: 0, vz: 0,
    yaw: 180, pitch: 0, onGround: false, times: p.times && seed == null ? { ...p.times, steer: [0, 0], drift: [0, 0] } : fresh(seed) };
}

// To the bottom of the floor, with a new sum. They come up fast, with a sum
// they have not read: the next landing is free. (In a room a wrong pad ends
// the body where it stands and it comes back there, match.mjs; flown alone,
// it falls off the tower.)
function dropped(t, kind) {
  const n = t.n > 0 ? Math.floor((t.n - 1) / COURT.each) * COURT.each + 1 : 0;
  const next = { ...t, n, streak: 0, free: n > 0, said: { ...t.said, kind, lost: t.streak, drop: true } };
  return n > 0 ? ask(next) : next;
}
// The run a body ended on a wrong pad comes back with: off the cloth, over the bottom of its floor.
export const back = t => ({ ...t, press: undefined, fall: undefined, from: t.n, said: t.said && { ...t.said, drop: false } });
// A landing on tramp `id`, on a pad or (0) the net between them.
export function land(t, id, pad) {
  const from = t.n, free = t.free;
  let next = { ...t, free: false, said: null };
  if (id === 0 && from === 0 && pad === 0) next = { ...next, count: t.count + 1, said: { kind: 'count', count: t.count + 1 } };
  else if (from === 0 && id <= 1) next = ask({ ...next, n: 1, said: { kind: 'go' } });
  else if (id !== from) next.said = { kind: 'stray' }; // not the one they were sent to: on to that one
  else if (pad === 0 || free) next.said = { kind: 'again' }; // no answer given, the same sum
  else if (pad === t.ask.right) {
    next = { ...next, streak: t.streak + 1, right: t.right + 1, best: Math.max(t.best, t.streak + 1) };
    next = from === COURT.length ? { ...next, n: 0, ask: null, said: { kind: 'finish', drop: true } } : ask({ ...next, n: from + 1, said: { kind: 'right' } });
  } else next = dropped({ ...next, said: { line: t.ask.line, sum: t.ask.n } }, 'miss');
  if (next.said.kind !== 'count') next.count = 0;
  next.launch = next.said.kind === 'count' ? FLIGHT.first + FLIGHT.idle * Math.min(next.count, 10) : speed(next.streak);
  next.calls = t.calls + 1; // one more thing said: the page sounds each once
  return next;
}

// One step of a body in the tower: the room's and the page's both.
// `cmd.fwd` and `cmd.right` push it up and across the screen, which never
// turns; `cmd.to` is a place to land, [x, z].
export function fly(p, cmd) {
  if (!p.alive || !p.times) return p;
  let t = p.times, { x, y, z } = p, vy = p.vy || 0;
  const k = 1 - Math.exp(-FLIGHT.ease * DT), far = Math.hypot(cmd.right || 0, cmd.fwd || 0), push = Math.max(1, far);
  const steer = [t.steer[0] + ((cmd.right || 0) / push * FLIGHT.steer - t.steer[0]) * k, t.steer[1] + (-(cmd.fwd || 0) / push * FLIGHT.steer - t.steer[1]) * k];
  const out = (more, over) => ({ ...p, x, y, z, vy, onGround: false, ...over, times: { ...t, steer, ...more } });

  // Over the edge: down past the tower to the ice, steering still, and an ordinary body again there.
  if (t.fall != null) {
    vy = Math.max(-FLIGHT.drop, vy - FLIGHT.gravity * DT);
    x += steer[0] * DT; y += vy * DT; z += steer[1] * DT;
    if (y - EYE <= 0) return leave({ ...p, x, z });
    return out({ fall: t.fall + 1 }, { vx: steer[0], vz: steer[1] });
  }
  // On the cloth: down for half the press and up for the rest, then away.
  if (t.press) {
    const half = FLIGHT.press / 2, ticks = t.press.ticks + 1, c = centre(t.press.id);
    if (ticks >= FLIGHT.press) {
      y = c.y + EYE;
      if (t.said?.drop) return out({ press: undefined, fall: 0, drift: [0, 0] }, { vx: 0, vy: 0, vz: 0 });
      // Bound for another tramp, the launch throws it to the middle of that one.
      const to = centre(t.n), time = flight(t.launch, to.y - c.y);
      const drift = t.n === t.press.id ? [0, 0] : [(to.x - x) / time, (to.z - z) / time];
      return out({ press: undefined, from: t.press.id, drift }, { vx: drift[0], vy: t.launch, vz: drift[1] });
    }
    const down = ticks <= half ? Math.sin(ticks / half * Math.PI / 2) : Math.cos((ticks - half) / half * Math.PI / 2);
    x += steer[0] * 0.5 * DT; z += steer[1] * 0.5 * DT;
    return out({ press: { ...t.press, ticks } }, { x, z, y: c.y + EYE - t.press.depth * down, vx: steer[0] * 0.5, vy: 0, vz: steer[1] * 0.5, onGround: true });
  }
  // In the air: what the launch gave it, what the stick adds, and as far toward the touch as there is time to go.
  const feet = y - EYE, left = falls(feet, vy, level(t.n));
  let vx = t.drift[0] + steer[0], vz = t.drift[1] + steer[1];
  if (cmd.to) {
    const dx = cmd.to[0] - (x + t.drift[0] * left), dz = cmd.to[1] - (z + t.drift[1] * left), gap = Math.hypot(dx, dz);
    if (gap > 0.015) { const v = Math.min(FLIGHT.reach, gap * 16, gap / DT); vx += dx / gap * v; vz += dz / gap * v; }
  }
  vy -= FLIGHT.gravity * DT;
  x += vx * DT; y += vy * DT; z += vz * DT;
  const now = y - EYE, under = vy < 0 && find(x, z, now);
  if (under && now <= level(under[0]) && feet > level(under[0]) - FLIGHT.catch) {
    const [id, pad] = under, deep = depth(-vy), top = level(id);
    // A fast body is already into the cloth when it is noticed. Carry on from there.
    const into = Math.round(Math.asin(Math.min(1, (top - now) / deep)) / (Math.PI / 2) * FLIGHT.press / 2);
    t = land(t, id, pad);
    return out({ press: { id, pad, ticks: into, depth: deep }, drift: [0, 0] }, { y: Math.max(now, top - deep) + EYE, vx: 0, vy: 0, vz: 0, onGround: true });
  }
  if (now <= 0) return leave({ ...p, x, z });
  if (vy < 0 && now < Math.min(level(t.from), level(t.n)) - FLIGHT.edge) {
    t = { ...t, streak: 0, count: 0, said: { kind: 'fell', lost: t.streak }, calls: t.calls + 1 };
    return out({ fall: 0, drift: [0, 0] }, { vx, vz });
  }
  return out({}, { vx, vz, yaw: Math.hypot(vx, vz) > 1 ? (Math.atan2(vx, vz) * 180 / Math.PI + 360) % 360 : p.yaw });
}
// How long until feet at `y`, going up at `up`, are down at `floor`.
export const falls = (y, up, floor) => (up + Math.sqrt(Math.max(0, up * up + 2 * FLIGHT.gravity * (y - floor)))) / FLIGHT.gravity;
// Where a flight comes down if the stick is let go now, with the touch it has: for the landing's shadow.
// (2026-12-28, @jeffrey: "the preview circle is a bit off … for where you land vs there the circle shows up".
// What the stick has put on eases off, it does not stop: the body glides that much further, and so does the shadow.)
export function landing(p, to) {
  const t = p.times, feet = p.y - EYE, left = falls(feet, p.vy || 0, level(t.n));
  const glide = DT / Math.expm1(FLIGHT.ease * DT) * -Math.expm1(-FLIGHT.ease * left);
  let x = p.x + t.drift[0] * left + t.steer[0] * glide, z = p.z + t.drift[1] * left + t.steer[1] * glide;
  if (to) {
    const dx = to[0] - x, dz = to[1] - z, gap = Math.hypot(dx, dz), some = Math.min(1, FLIGHT.reach * left / Math.max(0.01, gap));
    x += dx * some; z += dz * some;
  }
  const under = find(x, z, level(t.n));
  return { x, y: level(under ? under[0] : t.n), z, left, good: !!under, pad: under?.[1] ?? null };
}
// A touch just past a tramp's round edge means the edge. → [x, z]
export function settle(id, x, z) {
  const c = centre(id), dx = x - c.x, dz = z - c.z, far = Math.hypot(dx, dz);
  if (far <= COURT.net || far > COURT.net + 2.7) return [x, z];
  return [c.x + dx * (COURT.net - 0.6) / far, c.z + dz * (COURT.net - 0.6) / far];
}

// 🎥 The camera stays overhead and never turns: left stays left. It keeps back
// while there is a choice to make and closes on the body for the hit; it leans
// toward the tramp the body is bound for. → how far above, and 0…1 for how tightly it follows.
const PEEK = { wide: 13.8, close: 5.1, deciding: 14.4 };
export function peek(height) {
  let s = Math.max(0, Math.min(1, height / PEEK.deciding));
  s = s * s * (3 - 2 * s);
  return [PEEK.close + (PEEK.wide - PEEK.close) * s, 1 - s];
}
// One step of a spring toward `want`, in small steps so a slow frame cannot blow it up. → [at, rate]
export function spring(at, rate, want, quick, damping, dt) {
  while (dt > 1e-6) {
    const step = Math.min(dt, 1 / 240);
    rate += (quick * quick * (want - at) - 2 * damping * quick * rate) * step;
    at += rate * step;
    dt -= step;
  }
  return [at, rate];
}
// How much of the top of a bounce this is: 1 as it hangs, 0 while it still flies fast.
export function hang(up) {
  const w = Math.max(0, Math.min(1, 1.35 * (1 - Math.abs(up) / 12.6)));
  return w * w * (3 - 2 * w);
}
// A focus ring turns evenly in one over the distance, not in the distance.
const turned = far => 3 / Math.max(far, 0.3);
// rax's film lens over the tower (film/camera.mjs, by way of the Roblox kit's Lens). It pulls focus as an
// operator does: off the wrong way a little, past the subject, and back. It punches wide on a hit, closes
// in at the top of a bounce, and leans into a turn. `calm` (reduced motion) keeps the follow and drops the rest.
// 🎥 Into the tower and out of it the picture is carried, not cut (2026-12-28, @jeffrey: "dynamically transition
// camera"): from the body's own eye, looking where it looked, up and over to the overhead camera in `HAND.in`
// seconds; and from wherever that camera was, back down into the eye in `HAND.out` once the body is on the ice.
const HAND = { in: 1.15, out: 0.85 };
const eased = k => k <= 0 ? 0 : k >= 1 ? 1 : k * k * (3 - 2 * k);
const head = (p, look, like) => ({ ...like, x: p.x, y: p.y, z: p.z, yaw: look.yaw, pitch: look.pitch, roll: 0, focalLength: 12, aperture: 16 }); // (12: the eye's own lens, ninety degrees)
function between(a, b, k) {
  const mix = key => a[key] + (b[key] - a[key]) * k, turn = ((b.yaw - a.yaw) % 360 + 540) % 360 - 180;
  return { ...b, x: mix('x'), y: mix('y'), z: mix('z'), yaw: a.yaw + turn * k, pitch: mix('pitch'), roll: mix('roll'), focalLength: mix('focalLength'), aperture: mix('aperture') };
}
export function operator(calm = false) {
  let watching = null, ring = turned(12), turning = 0, wide = 0, widening = 0, roll = 0, on = null, gone = 0;
  let from = null, come = 0, last = null, went = 0;
  return {
    hit(hard) { if (!calm) widening += 190 * hard; },
    clear() { watching = null; },
    // The way out: `look` ({ yaw, pitch }) is where the body's eye looks now. → the camera, or null once the eye has the picture again.
    handover(p, look, dt) {
      went += dt;
      if (!last || calm || went >= HAND.out) { last = null; return null; }
      return between(last, head(p, look, last), eased(went / HAND.out));
    },
    // How far out it is, 0 to 1 (1: the eye's own picture).
    leaving: () => last ? Math.min(1, went / HAND.out) : 1,
    // `to`: the landing place the touch asks for, if any; `look`: where the body's own eye looks. → the picture's camera (view.mjs `camera`)
    shot(p, to, dt, look = null) {
      // 💥 A body that is out is watched where it came apart, the lens closing on it. One falling off the tower is
      // followed from a way up. Neither leans on to a tramp ahead.
      const t = p.times, feet = p.y - EYE, vy = p.vy || 0, out = p.alive === false, loose = out || t.fall != null, middle = loose ? p : centre(t.n);
      const [back, tight] = out ? peek(2.4) : t.fall != null ? peek(PEEK.deciding) : peek(feet - level(vy > 0 ? t.from : t.n)), mine = 0.5 + 0.4 * tight;
      gone = out ? gone + dt : 0;
      let ax = middle.x - p.x, az = middle.z - p.z;
      const far = Math.hypot(ax, az), carried = far >= COURT.apart;
      if (carried) { ax *= COURT.apart / far; az *= COURT.apart / far; }
      const want = { x: p.x + ax * (1 - mine), y: p.y + back, z: p.z + back / 6 + az * (1 - mine) };
      // Carried along by the flight, or a long one would leave it behind.
      if (watching && !t.press && t.fall == null) { watching.x += t.drift[0] * (carried ? 1 : mine) * dt; watching.z += t.drift[1] * (carried ? 1 : mine) * dt; }
      if (!watching) { watching = { ...want }; from = !calm && look ? { yaw: look.yaw, pitch: look.pitch } : null; come = 0; }
      if (Math.hypot(watching.x - want.x, watching.y - want.y, watching.z - want.z) > 36) watching = { ...want };
      const side = 1 - Math.exp(-9 * dt), rise = 1 - Math.exp(-14 * dt);
      watching.x += (want.x - watching.x) * side; watching.y += (want.y - watching.y) * rise; watching.z += (want.z - watching.z) * side;
      // The focus goes up with the body and stays for the wave, then drops to where it will land.
      const flying = out || vy > -4.8 || !!t.press, spot = landing(p, to), subject = flying ? 'body' : 'landing';
      const reach = flying ? Math.hypot(watching.x - p.x, watching.y - p.y, watching.z - p.z) : Math.hypot(watching.x - spot.x, watching.y - spot.y, watching.z - spot.z);
      if (subject !== on) { on = subject; if (!calm) turning -= (turned(reach) - ring) * 4; }
      [ring, turning] = spring(ring, turning, turned(reach), 11, 0.5, dt);
      [wide, widening] = spring(wide, widening, 0, 12, 0.42, dt);
      const lean = calm ? 0 : Math.max(-1, Math.min(1, -(t.steer[0] + (to ? (to[0] - spot.x) * 3 : 0)) / 12)) * 4;
      roll += (lean - roll) * (1 - Math.exp(-6 * dt));
      const close = Math.min(1, gone / 2.6), fov = Math.max(26, Math.min(100, 70 + wide - (calm || out ? 0 : 7 * hang(vy)) - 26 * close * close * (3 - 2 * close)));
      const over = { ...watching, times: true, yaw: 180, pitch: -82, roll: roll * Math.PI / 180, focalLength: 12 / Math.tan(fov * Math.PI / 360),
        focusDistance: 3 / Math.max(ring, 0.02), aperture: 9, spot }; // (9: the ice far below is still the ice; at 2 it was a white blur. 2026-12-28, @jeffrey: "keep ice as the floor")
      come += dt; went = 0;
      // (The first of it is from the body's own eye: the picture goes up out of the head it was in.)
      return (last = from && come < HAND.in ? between(head(p, from, over), over, eased(come / HAND.in)) : over);
    },
  };
}

// 🎹 Typing an answer, the way Menu Band picks an instrument: digits typed close
// together are one number. A slow typist is waited for while an answer still begins that way.
export const KEYS = Object.freeze({ pause: 0.8, breath: 0.42 });
export function joined(typed, digit, gap, list) {
  const longer = typed + digit, longest = Math.max(0, ...list.map(n => String(n).length));
  const begun = list.some(n => String(n).startsWith(longer));
  return longer.length > longest || (gap > KEYS.pause && !begun) ? digit : longer;
}

// 🎮 The scheme, as the client and the view read it (schemes.mjs). It claims no
// room by name: the origin plays it while the bowl's mode is `times`.
export const SCHEME = Object.freeze({
  name: TIMES,
  at: () => false,
  times: true,
  hud: Object.freeze({ reticle: false, face: false, aim: false }),
  legend: Object.freeze({
    keys: [
      [['←', ['ArrowLeft', 'KeyA']], ['↑', ['ArrowUp', 'KeyW']], ['↓', ['ArrowDown', 'KeyS']], ['→', ['ArrowRight', 'KeyD']], ' steer'],
      [['0-9', 'Digit0'], ' type the answer'],
      ['land on the right answer'],
    ],
    pad: ['[LS] steer', 'land on the right answer'],
    touch: [],
  }),
});
