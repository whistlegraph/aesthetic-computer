import {droneContact} from './drone-parts.mjs';
import { ENEMIES } from './enemies.mjs';
import { sourceGeometry, sourceFrame } from './object-language.mjs';
import { rayBox } from './world.mjs';

const stages = new Map();
// The object language fits a loose object above a floor. Flying actors pivot about
// the middle of the unanimated stage instead. Rendering and hits use this same offset.
export function bossBody(kind, stage = 0) {
  const def = ENEMIES[kind]?.stages?.[stage];
  if (!def) return null;
  if (!stages.has(def)) {
    const shape = sourceGeometry({ name: ENEMIES[kind].name, source: def.body });
    const vertices = sourceFrame(shape, 0).vertices;
    let low = Infinity,
      high = -Infinity;
    for (let i = 1; i < vertices.length; i += 6) {
      low = Math.min(low, vertices[i]);
      high = Math.max(high, vertices[i]);
    }
    stages.set(def, { shape, centerY: (low + high) / 2 });
  }
  return stages.get(def);
}
export const formedEnemy = (age) => (age == null ? 1 : Math.min(1, 0.15 + Math.max(0, age) * 2.3));
export function bossCollider(head, time = 0, age) {
  const body = bossBody(head.kind, head.stage);
  if (!body) return null;
  const v = sourceFrame(body.shape, time).vertices,
    mesh = new Float32Array(v.length / 2);
  const scale = formedEnemy(age),
    yaw = ((head.yaw || 0) * Math.PI) / 180,
    c = Math.cos(yaw),
    s = Math.sin(yaw);
  const box = {
    xMin: Infinity,
    xMax: -Infinity,
    yMin: Infinity,
    yMax: -Infinity,
    zMin: Infinity,
    zMax: -Infinity,
  };
  for (let i = 0, j = 0; i < v.length; i += 6, j += 3) {
    const x = (mesh[j] = head.x + (v[i] * c + v[i + 2] * s) * scale),
      y = (mesh[j + 1] = head.y + (v[i + 1] - body.centerY) * scale),
      z = (mesh[j + 2] = head.z + (v[i + 2] * c - v[i] * s) * scale);
    box.xMin = Math.min(box.xMin, x);
    box.xMax = Math.max(box.xMax, x);
    box.yMin = Math.min(box.yMin, y);
    box.yMax = Math.max(box.yMax, y);
    box.zMin = Math.min(box.zMin, z);
    box.zMax = Math.max(box.zMax, z);
  }
  return { box, mesh };
}
// Double-sided Möller–Trumbore. The bounds reject distant shots before the
// triangle loop, including pellets testing other enemies in the same tick.
export function actorRay(from, dir, actor, limit = Infinity) {
  if (actor.droneScale) return droneContact(from,dir,actor,limit,actor.droneScale).distance;
  const hull = actor.collider;
  const broad = rayBox(from, dir, hull?.box || actor.box, limit);
  if (!hull || !Number.isFinite(broad)) return broad;
  const v = hull.mesh;
  let nearest = Infinity;
  for (let i = 0; i < v.length; i += 9) {
    const ax = v[i],
      ay = v[i + 1],
      az = v[i + 2],
      ux = v[i + 3] - ax,
      uy = v[i + 4] - ay,
      uz = v[i + 5] - az,
      vx = v[i + 6] - ax,
      vy = v[i + 7] - ay,
      vz = v[i + 8] - az;
    const px = dir.y * vz - dir.z * vy,
      py = dir.z * vx - dir.x * vz,
      pz = dir.x * vy - dir.y * vx;
    const det = ux * px + uy * py + uz * pz;
    if (Math.abs(det) < 1e-9) continue;
    const tx = from.x - ax,
      ty = from.y - ay,
      tz = from.z - az;
    const u = (tx * px + ty * py + tz * pz) / det;
    if (u < 0 || u > 1) continue;
    const qx = ty * uz - tz * uy,
      qy = tz * ux - tx * uz,
      qz = tx * uy - ty * ux;
    const w = (dir.x * qx + dir.y * qy + dir.z * qz) / det;
    if (w < 0 || w + u > 1) continue;
    const d = (vx * qx + vy * qy + vz * qz) / det;
    if (d >= 0 && d <= limit && d < nearest) nearest = d;
  }
  return nearest;
}
