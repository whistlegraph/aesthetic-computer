// 🎥 The cameras go where the game is (2026-12-19, @jeffrey: "these jungle
// games… need to be followed by the streaming cameras, and title cam /
// attract mode cameras… no need to just focus on the bowl"). A page that only
// looks on (a guest's TV, the title and attract cameras, the TikTok LIVE
// operator) leaves the bowl for the jungle when bodies are on the trail, and
// comes back when they are gone. With bodies in both it gives each a turn.
// On the trail it flies behind and above the body furthest along it.
import { JUNGLE, JUNGLE_ROOM } from './jungle.mjs';

export const CAM_SETTLE = 3000; // (ms in a room before it may leave it again)
export const CAM_TURN = 20000; // (ms with each, when there are bodies in both)

// Which room a camera in `room` should be in: `here` and `there` are the living bodies in this room and the other.
export function cameraRoom({ room, home, here, there, sinceMoved, followedLeft = false }) {
  const other = room === JUNGLE_ROOM ? home : JUNGLE_ROOM;
  if (room !== home && room !== JUNGLE_ROOM) return room;
  if (sinceMoved < CAM_SETTLE) return room;
  if (!there) return room === JUNGLE_ROOM && !here ? home : room; // (nobody on the trail: the bowl is where the titles are)
  if (!here || followedLeft) return other;
  return sinceMoved > CAM_TURN ? other : room;
}

// The body the trail's camera keeps to: the one furthest up it.
export const trailLead = (bodies) => bodies.reduce((best, b) => (b && b.alive && (!best || b.z > best.z) ? b : best), null);

// Behind and above a body on the trail, looking past it at what comes down the trail.
export function trailShot(body, seconds = 0) {
  if (!body) { // (nobody yet: drift up the trail from its start)
    const z = -JUNGLE.half + 6 + (seconds * 1.2) % 20;
    return look(0, 4.2, z, 0, 1.6, z + 10, 14);
  }
  const yaw = (body.lookYaw ?? body.yaw ?? 0) * Math.PI / 180, edge = JUNGLE.trail - 1.2;
  const sway = 0.9 * Math.sin(seconds * 0.35);
  const x = Math.max(-edge, Math.min(edge, body.x - 4.6 * Math.sin(yaw) + sway));
  const z = Math.max(-JUNGLE.half + 2.2, Math.min(JUNGLE.half - 2.2, body.z - 4.6 * Math.cos(yaw)));
  return look(x, body.y + 1.7, z, body.x + 2.5 * Math.sin(yaw), body.y + 0.3, body.z + 2.5 * Math.cos(yaw), 15);
}
function look(x, y, z, lx, ly, lz, focalLength) {
  return { x, y, z, lx, ly, lz, yaw: Math.atan2(lx - x, lz - z) * 180 / Math.PI, pitch: Math.atan2(ly - y, Math.hypot(lx - x, lz - z)) * 180 / Math.PI, focalLength };
}
