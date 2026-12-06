// 🪽 Dying, seen from heaven (2026-12-04, @jeffrey: "when dying in rax can you
// come from heaven, drop down from really far, world chunks in, then you watch
// death, then you are allowed to leave that"). Before it the body stood again
// a second after it fell while its last seconds were still playing on the wrist.
//
// Now the body stays down (match.mjs linger) while the eye:
//   fall   is far over the place at once (2026-12-05, @jeffrey: "when i die can we teleport in from top right away … no need for 'rise'") and drops down over it, the world coming in round it in rings as it comes (view.mjs reveal);
//   watch  stands off the place and watches the death played again (the reel's cuts), round and round;
// and after SHOW.watch of that (eight seconds, counted down on the screen) the body stands again by itself: no button (2026-12-06, @jeffrey: "an 8 second countdown there until respawn / auto-rise … no button to rise it should just all happen automatically").
// While it watches the eye cuts between three places (beside, over, low and close) and the lens tints the world (view.mjs).
// Pure: the times and places only. client.mjs keeps the show; view.mjs draws it.

export const SHOW = {
  fall: 0, // ms coming down on to the place of the death: none (2026-12-06, @jeffrey: "it tries to drop you in the same death spot … it needs to play ur death THEN drop u to spawn"). The death is watched at once; the drop from the sky is the body's own, at its spawn (match.mjs deathWatched).
  watch: 8000, // ms watching before the body stands by itself
  shot: 2700, // ms on each camera place while watching
  height: 600, // m over the place at the top
  back: 6, // m off the body while it is watched
  up: 2.6, // m over it
  most: 30000, // ms at most before the body stands anyway (match.mjs LINGER_MOST)
  reach: 520, // m of world in by the end of the fall
};

const SHOTS = [[SHOW.back, SHOW.up, 0], [2.2, 9, 0.6], [3.4, 0.7, Math.PI]]; // [metres off, metres over, radians round]
const clamp01 = (t) => Math.max(0, Math.min(1, t));
const smooth = (t) => t * t * (3 - 2 * t);
const DEG = 180 / Math.PI;

// A camera at `eye` looking at `at`: { x, y, z, yaw, pitch } in degrees, as view.mjs takes it.
export function lookAt(eye, at) {
  const dx = at.x - eye.x, dy = at.y - eye.y, dz = at.z - eye.z;
  return { x: eye.x, y: eye.y, z: eye.z, yaw: Math.atan2(dx, dz) * DEG, pitch: Math.atan2(dy, Math.hypot(dx, dz)) * DEG };
}

export function showPhase(show, now) {
  const t = now - show.at;
  return t < SHOW.fall ? 'fall' : 'watch';
}

// 🎥 Where the eye is: `spot` is where the body fell, `from` the eye as it was ({ x, y, z, yaw, pitch }),
// `target` (while watching) where the body is in the tape. Also how far round the spot the world is in (null: all of it).
export function showCamera(show, now, target = null) {
  const { spot, from } = show, t = now - show.at;
  const heading = (from.yaw || 0) / DEG, ox = -Math.sin(heading) * SHOW.back, oz = -Math.cos(heading) * SHOW.back;
  const top = { x: spot.x, y: spot.y + SHOW.height, z: spot.z };
  if (t < SHOW.fall) {
    const k = clamp01(t / SHOW.fall), down = 1 - Math.pow(1 - k, 3); // (fast from the top, easing in to land)
    const watch = { x: spot.x + ox, y: spot.y + SHOW.up, z: spot.z + oz };
    const side = smooth(clamp01((k - 0.55) / 0.45)); // (straight down over it, then off to the side to watch)
    const eye = { x: top.x + (watch.x - top.x) * side, y: top.y + (watch.y - top.y) * down, z: top.z + (watch.z - top.z) * side };
    const look = lookAt(eye, { x: spot.x, y: spot.y + 0.9, z: spot.z });
    const pitch = Math.max(-89, -89 + (look.pitch + 89) * side);
    // The world comes in round the place as the eye comes down: a ring of it at a time.
    const reveal = { x: spot.x, z: spot.z, r: 4 + SHOW.reach * Math.pow(clamp01((k - 0.05) / 0.9), 1.6) };
    return { camera: { ...eye, yaw: side > 0.02 ? look.yaw : from.yaw || 0, pitch }, reveal };
  }
  // 📼 Watching: a slow turn round the body as it was.
  // 🎬 Three places, one after another: beside it, over it, low and close from the other side. Each still turns slowly.
  const at = target || spot, watched = t - SHOW.fall, turn = watched / 1000 * 0.22;
  const [back, up, round] = SHOTS[Math.floor(watched / SHOW.shot) % SHOTS.length];
  const eye = { x: at.x - Math.sin(heading + round + turn) * back, y: at.y + up, z: at.z - Math.cos(heading + round + turn) * back };
  return { camera: lookAt(eye, { x: at.x, y: at.y + 0.6, z: at.z }), reveal: null };
}

// ✂️ The tick the death's cuts are at, `seconds` into watching them, round and round; `lap` counts the times through.
export function cutAt(cuts, hz, seconds) {
  if (!cuts?.length) return null;
  const spans = cuts.map((c) => (c.end - c.start) / hz / (c.rate || 1)), whole = spans.reduce((a, b) => a + b, 0);
  if (!(whole > 0)) return null;
  const lap = Math.floor(seconds / whole);
  let s = seconds - lap * whole;
  for (let n = 0; n < cuts.length; n++) {
    if (s <= spans[n] || n === cuts.length - 1) {
      const c = cuts[n];
      return { tick: c.start + Math.min(s, spans[n]) * hz * (c.rate || 1), n, lap, rate: c.rate || 1, zoom: c.zoom };
    }
    s -= spans[n];
  }
  return null;
}

// ⏳ How long until the body stands by itself, in ms (SHOW.watch at the moment the eye lands, 0 when it is time).
export function riseLeft(show, now) {
  return Math.max(0, Math.min(SHOW.watch, SHOW.fall + SHOW.watch - (now - show.at)));
}

// 🚪 May the body stand again: once the cuts have been seen through (or there were none to see, or it has been long enough).
export function mayLeave(show, now, lap) {
  const watching = now - show.at - SHOW.fall;
  return watching > 0 && (lap >= 1 || !show.cuts || watching > 9000);
}
