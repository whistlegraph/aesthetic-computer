// 🎥 The film camera: where it stands and where it looks, for one shot at
// one moment. Pure arithmetic, shared by the page that films and the tests.
// (The words a director says, "push cu nova 85mm f/1.4", are vocabulary.mjs:
// it settles each into one of these.)
//
// A shot is a plain object:
//   { kind: 'still',  at: [x, y, z], look }
//   { kind: 'move',   from: [x, y, z], to: [x, y, z], look, seconds, ease }
//   { kind: 'follow', who, back, up, side, look }    behind an actor's shoulders
//   { kind: 'orbit',  around, radius, height | above, period, phase }
// `look`, `who` and `around` are a handle (the actor's head), 'ball', or a point.
// Any shot takes `zoom` (1 is the room's own lens), `zoomTo` with `seconds`,
// and `smooth` (how quickly the camera catches up, per second; 0 is locked).
// focalLength (mm), aperture (f-number) and focusDistance (metres) accept
// matching To endpoints. With an aperture and a subject, focus tracks that subject.
// `rides: true` puts the camera in the elevator car's frame: it travels with a ride.
// `within` keeps the camera inside a square room of that half-width (the
// director sets 7.6, a rax room's walls, unless a shot says `within: false`).
//
// And for the vocabulary's moves:
//   lookTo (a pan from look to it), lookY (metres added to what is looked at:
//   a framing aims below the eyes), yawTo / pitchTo (a pan or tilt by degrees
//   with no subject), roll / rollTo (degrees: a Dutch angle), sweep (an orbit
//   that turns this many degrees over `seconds` and stops: an arc), ahead (a
//   follow that looks this many metres past its subject: a point of view),
//   focusOn / focusOnTo (focus on a subject other than the one looked at, and
//   a rack from one to another, in dioptres as a focus ring turns),
//   autofocus (true or { speed, damping, band, lag, hunt, from }: the lens
//   finds its own focus, hunting past it first), breathing (how much the
//   picture grows as focus comes near), shake (a hand-held operator, 1 is
//   typical) and float (a Steadicam's drift).
const RAD = Math.PI / 180;
export const EASES = {
  linear: (t) => t,
  in: (t) => t * t,
  out: (t) => 1 - (1 - t) ** 2,
  inOut: (t) => (t < 0.5 ? 2 * t * t : 1 - (-2 * t + 2) ** 2 / 2),
};
const clamp01 = (t) => Math.max(0, Math.min(1, t));
const lerp = (a, b, t) => a + (b - a) * t;
const point = (p) => (Array.isArray(p) ? { x: p[0], y: p[1], z: p[2] } : p);
// The short way round from one bearing to another, in degrees.
export const turn = (from, to) => ((((to - from) % 360) + 540) % 360) - 180;
// Yaw 0 looks along +z and 90 along +x, as world.mjs's direction().
export function aim(from, to) {
  const dx = to.x - from.x, dy = to.y - from.y, dz = to.z - from.z;
  return { yaw: (Math.atan2(dx, dz) / RAD + 360) % 360, pitch: Math.atan2(dy, Math.hypot(dx, dz)) / RAD };
}

// `find(handle)` answers an actor as the world has them ({ x, y, z, yaw },
// y at the eyes), or the ball, or null while they are elsewhere.
export function target(what, find) {
  if (what == null) return null;
  if (typeof what === 'string') return find(what);
  return point(what);
}
const raised = (p, dy) => (p && dy ? { ...p, y: p.y + dy } : p);
const distance = (a, b) => Math.max(0.25, Math.hypot(b.x - a.x, b.y - a.y, b.z - a.z));

// 🤲 An operator's hands: three sines that never line up, so the drift never repeats.
const wobble = (t, seed, f) => Math.sin(t * f + seed) + 0.6 * Math.sin(t * f * 2.13 + seed * 1.7) + 0.35 * Math.sin(t * f * 4.71 + seed * 2.9);

// 🔎 A contrast-detect lens finding its own focus, in dioptres (1 / metres). It
// holds while the picture is sharp enough (`band`); when the subject leaves
// that, it waits a beat (`lag`), sets off the wrong way (`hunt`), turns, runs
// past the subject and settles back, as an underdamped spring (`speed`,
// `damping`). It starts from where the last shot's lens was, or from
// infinity, or from `from` metres. Its precision goes with the lens: the blur of a focus error grows with
// the square of the focal length, so past 50 mm the band it holds in and the first wrong-way kick shrink
// by that square (at 650 mm a 50 mm lens's "sharp enough" is a smear).
export function autofocus(af, wanted, previous, dt, focalLength = 50) {
  const o = af === true ? {} : af, fine = Math.min(1, (50 / Math.max(1, focalLength)) ** 2);
  const speed = o.speed ?? 7, damping = o.damping ?? 0.32, band = (o.band ?? 0.025) * fine, lag = o.lag ?? 0.12, hunt = o.hunt ?? 0.55;
  let { at, rate, held, wait } = previous?.af ?? { at: o.from > 0 ? 1 / o.from : previous?.focusDistance > 0 ? 1 / previous.focusDistance : 0.005, rate: 0, held: false, wait: lag };
  if (held && Math.abs(wanted - at) > band * 2.5) { held = false; wait = lag; }
  if (!held) {
    if (wait > 0) {
      wait -= dt;
      if (wait <= 0) rate = -Math.sign(wanted - at) * hunt * speed * Math.min(1, Math.abs(wanted - at) + 0.15 * fine); // (off the wrong way first)
    } else {
      for (let left = dt; left > 1e-6; left -= 1 / 240) {
        const step = Math.min(left, 1 / 240);
        rate += (speed * speed * (wanted - at) - 2 * damping * speed * rate) * step;
        at += rate * step;
      }
      if (Math.abs(wanted - at) < band && Math.abs(rate) < band * speed) { held = true; rate = 0; }
    }
  }
  at = Math.max(0.005, at);
  return { at, rate, held, wait };
}

// The camera's pose `t` seconds into `shot`. `previous` and `dt` let a
// smoothed shot ease from where the camera was last frame.
export function pose(shot, t, find = () => null, previous = null, dt = 1 / 60) {
  const k = shot.seconds ? EASES[shot.ease || 'inOut'](clamp01(t / shot.seconds)) : 1;
  let at = null, look = raised(target(shot.look, find), shot.lookY), stride = null;
  if (shot.kind === 'still') at = point(shot.at);
  else if (shot.kind === 'move') {
    const a = point(shot.from), b = point(shot.to);
    at = { x: lerp(a.x, b.x, k), y: lerp(a.y, b.y, k), z: lerp(a.z, b.z, k) };
  } else if (shot.kind === 'follow') {
    const who = find(shot.who);
    if (!who) return previous;
    const yaw = (who.yaw || 0) * RAD, back = shot.back ?? 4, side = shot.side ?? 0;
    at = {
      x: who.x - Math.sin(yaw) * back + Math.cos(yaw) * side,
      y: who.y + (shot.up ?? 1),
      z: who.z - Math.cos(yaw) * back - Math.sin(yaw) * side,
    };
    if (shot.ahead) look ||= { x: who.x + Math.sin(yaw) * shot.ahead, y: who.y + (shot.lookY ?? 0), z: who.z + Math.cos(yaw) * shot.ahead };
    look ||= raised(who, shot.lookY);
  } else if (shot.kind === 'eye') {
    // 👁️ Out of a body's own eyes (2026-12-11, @jeffrey: "can prutti be from first person … so we see him going up to jeffrey … tapping on shoulder"): where it stands,
    // looking the way it looks, eased (an aim comes in steps; a head turns smoothly: `turn`, per second), bobbing and swaying a little with each step it takes
    // (a stride is two steps of about 0.75 m). The stage draws that body as rax draws its own through its eyes: no head, its hands up in the picture.
    const who = find(shot.who);
    if (!who) return previous;
    const before = previous?.base ?? previous, e = before ? 1 - Math.exp(-dt * (shot.turn ?? 10)) : 1;
    const yaw = before ? (before.yaw + turn(before.yaw, who.yaw || 0) * e + 360) % 360 : who.yaw || 0;
    const pitch = before ? lerp(before.pitch, who.pitch || 0, e) : who.pitch || 0;
    const speed = Math.hypot(who.vx || 0, who.vz || 0), walking = Math.min(1, speed / 1.2);
    stride = (previous?.stride ?? 0) + (speed * dt) / 1.5;
    const step = Math.sin(Math.PI * 2 * stride), r = (yaw - 90) * RAD;
    at = { x: who.x + Math.sin(r) * 0.012 * step * walking, y: who.y + 0.02 * (Math.abs(step) - 0.6) * walking * (shot.bob ?? 1), z: who.z + Math.cos(r) * 0.012 * step * walking };
    look = { x: at.x + Math.sin(yaw * RAD) * Math.cos(pitch * RAD) * 20, y: at.y + Math.sin(pitch * RAD) * 20, z: at.z + Math.cos(yaw * RAD) * Math.cos(pitch * RAD) * 20 };
  } else if (shot.kind === 'orbit') {
    const centre = target(shot.around, find);
    if (!centre) return previous;
    const turned = shot.sweep != null ? shot.sweep * k : (360 * t) / (shot.period ?? 20);
    const angle = ((shot.phase ?? 0) + turned) * RAD, r = lerp(shot.radius ?? 6, shot.radiusTo ?? shot.radius ?? 6, k);
    at = { x: centre.x + Math.sin(angle) * r, y: shot.above != null ? centre.y + lerp(shot.above, shot.aboveTo ?? shot.above, k) : (shot.height ?? 3), z: centre.z + Math.cos(angle) * r }; // (`above`: so high over a subject that moves up and down; `height`: over the ground)
    look ||= raised(centre, shot.lookY);
  }
  if (!at) return previous;
  if (shot.within) {
    at.x = Math.max(-shot.within, Math.min(shot.within, at.x));
    at.z = Math.max(-shot.within, Math.min(shot.within, at.z));
  }
  // A pan: from one subject to another, the short way round.
  const toward = raised(target(shot.lookTo, find), shot.lookY);
  let facing = look ? aim(at, look) : { yaw: shot.yaw ?? previous?.base?.yaw ?? previous?.yaw ?? 0, pitch: shot.pitch ?? previous?.base?.pitch ?? previous?.pitch ?? 0 };
  if (toward && look) {
    const b = aim(at, toward);
    facing = { yaw: (facing.yaw + turn(facing.yaw, b.yaw) * k + 360) % 360, pitch: lerp(facing.pitch, b.pitch, k) };
  } else if (!look && (shot.yawTo != null || shot.pitchTo != null)) {
    facing = { yaw: (facing.yaw + turn(facing.yaw, shot.yawTo ?? facing.yaw) * k + 360) % 360, pitch: lerp(facing.pitch, shot.pitchTo ?? facing.pitch, k) };
  }
  const zoom = shot.zoomTo ? lerp(shot.zoom ?? 1, shot.zoomTo, k) : shot.zoom ?? 1;
  const want = { ...at, ...facing, zoom, rides: !!shot.rides, ...(stride != null ? { stride } : {}) };
  // (Smoothing eases the operator's aim, not the hands' shake laid over it.)
  const before = previous?.base ?? previous;
  if (shot.smooth && before) {
    const s = 1 - Math.exp(-dt * shot.smooth);
    for (const axis of ['x', 'y', 'z']) want[axis] = lerp(before[axis], want[axis], s);
    // A drone lagging its mark still looks at its subject: the aim is taken
    // again from where the camera now is (not where it is headed), then eased.
    // (Aimed from the mark, a 30 m/s fall left the diver sinking out of frame.)
    if (look && !toward) Object.assign(want, aim(want, look));
    want.pitch = lerp(before.pitch, want.pitch, s);
    want.yaw = (before.yaw + turn(before.yaw, want.yaw) * s + 360) % 360;
    want.zoom = lerp(previous.zoom ?? 1, zoom, s);
  }
  for (const key of ['focalLength', 'aperture']) {
    const start = shot[key], end = shot[key + 'To'];
    if (Number.isFinite(start) && start > 0) {
      want[key] = Number.isFinite(end) && end > 0 ? lerp(start, end, k) : start;
    }
  }
  // Focus, in dioptres (a focus ring's scale): a set distance, a subject of its own, or what is looked at.
  let dioptres = null;
  const range = (a, b) => (a ? lerp(1 / distance(want, a), 1 / distance(want, b || a), k) : null);
  if (shot.focusDistance > 0) dioptres = lerp(1 / shot.focusDistance, 1 / (shot.focusDistanceTo > 0 ? shot.focusDistanceTo : shot.focusDistance), k);
  else if (shot.focusOn != null) dioptres = range(target(shot.focusOn, find), target(shot.focusOnTo, find));
  else if (want.aperture && look) dioptres = range(look, toward);
  if (dioptres != null && shot.autofocus) {
    want.af = autofocus(shot.autofocus, dioptres, previous, dt, want.focalLength || 50);
    dioptres = want.af.at;
  }
  if (dioptres != null) want.focusDistance = 1 / Math.max(0.005, dioptres);
  // 🫁 Focus breathing: the picture grows a little as focus comes near (most of all while a lens hunts).
  const breathing = shot.breathing ?? (shot.autofocus ? 0.05 : 0);
  if (breathing && want.focalLength && dioptres != null) want.focalLength *= 1 + breathing * Math.min(dioptres, 4) / 4;
  const roll = shot.rollTo != null ? lerp(shot.roll ?? 0, shot.rollTo, k) : shot.roll ?? 0;
  want.base = { x: want.x, y: want.y, z: want.z, yaw: want.yaw, pitch: want.pitch };
  let tilt = roll;
  if (shot.shake || shot.float) {
    const hand = shot.shake || 0, glide = shot.float || 0, s = shot.seed ?? 1.3;
    want.x += 0.012 * hand * wobble(t, s, 5.1) + 0.035 * glide * wobble(t, s + 4, 0.55);
    want.y += 0.01 * hand * wobble(t, s + 1, 6.3) + 0.025 * glide * wobble(t, s + 5, 0.43);
    want.z += 0.012 * hand * wobble(t, s + 2, 4.4) + 0.035 * glide * wobble(t, s + 6, 0.61);
    want.yaw = (want.yaw + 0.45 * hand * wobble(t, s + 3, 3.7) + 0.2 * glide * wobble(t, s + 7, 0.37) + 360) % 360;
    want.pitch += 0.35 * hand * wobble(t, s + 8, 4.9) + 0.15 * glide * wobble(t, s + 9, 0.47);
    tilt += 0.6 * hand * wobble(t, s + 10, 3.1) + 0.5 * glide * wobble(t, s + 11, 0.29);
  }
  if (tilt) want.roll = tilt * RAD; // (radians, as the client's own drone rolls)
  return want;
}
