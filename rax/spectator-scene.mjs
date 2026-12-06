// The triangle sink takes screen x/y, depth and RGB, the same arguments as
// OskiewarScene3D.triangle. Native, WebGPU and the Wasm test host share it.
import { drawDrone, drawBody, seatColor } from "./spectator-models.mjs";

const near = 0.25,
  deg = Math.PI / 180;
export function newEye() {
  return {
    x: 4,
    y: 3.5,
    z: -8,
    yaw: -23,
    pitch: -13,
    keys: new Set(),
    last: 0,
  };
}
export function moveEye(e, now) {
  const dt = e.last ? Math.min(0.1, Math.max(0, (now - e.last) / 1000)) : 0;
  e.last = now;
  const axis = (positive, negative) =>
    Number(e.keys.has(positive)) - Number(e.keys.has(negative));
  e.yaw += axis("arrowright", "arrowleft") * 90 * dt;
  e.pitch = Math.max(
    -85,
    Math.min(85, e.pitch + axis("arrowup", "arrowdown") * 75 * dt),
  );
  const f = axis("w", "s"),
    r = axis("d", "a"),
    speed = (6 * dt) / Math.max(1, Math.hypot(f, r));
  const yaw = e.yaw * deg,
    pitch = e.pitch * deg;
  e.x += (Math.sin(yaw) * Math.cos(pitch) * f + Math.cos(yaw) * r) * speed;
  e.y += Math.sin(pitch) * f * speed;
  e.z += (Math.cos(yaw) * Math.cos(pitch) * f - Math.sin(yaw) * r) * speed;
}

export function projection(eye, width, height, emit) {
  const sy = Math.sin(eye.yaw * deg),
    cy = Math.cos(eye.yaw * deg),
    sp = Math.sin(eye.pitch * deg),
    cp = Math.cos(eye.pitch * deg);
  const focal = height / (2 * Math.tan((65 * deg) / 2));
  function view([x, y, z]) {
    x -= eye.x;
    y -= eye.y;
    z -= eye.z;
    const ahead = x * sy + z * cy;
    return [x * cy - z * sy, y * cp - ahead * sp, ahead * cp + y * sp];
  }
  function screen([x, y, z]) {
    return [
      width / 2 + (x * focal) / z,
      height / 2 - (y * focal) / z,
      1 - (2 * near) / z,
    ];
  }
  function face(a, b, c, color) {
    const points = [view(a), view(b), view(c)];
    if (points.every((p) => p[2] < near)) return;
    let polygon = points;
    if (points.some((p) => p[2] < near)) {
      polygon = [];
      for (let i = 0; i < 3; i++) {
        const p = points[i],
          q = points[(i + 1) % 3];
        if (p[2] >= near) polygon.push(p);
        if (p[2] >= near !== q[2] >= near) {
          const t = (near - p[2]) / (q[2] - p[2]);
          polygon.push([
            p[0] + t * (q[0] - p[0]),
            p[1] + t * (q[1] - p[1]),
            near,
          ]);
        }
      }
    }
    const out = polygon.map(screen);
    if (
      out.every((p) => p[0] < 0) ||
      out.every((p) => p[0] >= width) ||
      out.every((p) => p[1] < 0) ||
      out.every((p) => p[1] >= height)
    )
      return;
    for (let i = 1; i < out.length - 1; i++)
      emit(
        ...out[0],
        ...out[i],
        ...out[i + 1],
        color >> 16,
        (color >> 8) & 255,
        color & 255,
      );
  }
  return {
    face,
    point(p) {
      const v = view(p);
      return v[2] >= near ? screen(v) : null;
    },
  };
}
const faces = [
  [0, 1, 3, 2],
  [4, 6, 7, 5],
  [0, 4, 5, 1],
  [2, 3, 7, 6],
  [0, 2, 6, 4],
  [1, 5, 7, 3],
];
const tint = (c, k) =>
  (Math.min(255, Math.round((c >> 16) * k)) << 16) |
  (Math.min(255, Math.round(((c >> 8) & 255) * k)) << 8) |
  Math.min(255, Math.round((c & 255) * k));
function primitives(face, transform = (p) => p) {
  function quad(a, b, c, d, color) {
    face(a, b, c, color);
    face(a, c, d, color);
  }
  return {
    quad(a, b, c, d, color) {
      quad(transform(a), transform(b), transform(c), transform(d), color);
    },
    box(
      x,
      y,
      z,
      w,
      h,
      d,
      color,
      side = tint(color, 0.78),
      top = tint(color, 1.12),
    ) {
      const points = Array.from({ length: 8 }, (_, i) =>
        transform([
          x + ((i & 1) - 0.5) * w,
          y + (((i >> 1) & 1) - 0.5) * h,
          z + (((i >> 2) & 1) - 0.5) * d,
        ]),
      );
      faces.forEach(([a, b, c, d], i) =>
        quad(
          points[a],
          points[b],
          points[c],
          points[d],
          i === 3 ? top : i >= 4 ? side : color,
        ),
      );
    },
  };
}
export function stageTriangles(scene, stones) {
  const triangles = [];
  const mesh = primitives((...tri) => triangles.push(tri));
  for (const b of scene?.shapes || []) {
    if (b.k !== "box" || (b.role === "roof" && b.round)) continue;
    mesh.box(
      (b.x0 + b.x1) / 2,
      (b.y0 + b.y1) / 2,
      (b.z0 + b.z1) / 2,
      b.x1 - b.x0,
      b.y1 - b.y0,
      b.z1 - b.z0,
      b.role === "street" ? 0x323340 : 0x535c6b,
    );
  }
  for (const [a, b, c, inks] of stones || [])
    triangles.push([a, b, c, inks[1]]);
  return triangles;
}
export function drawOccupants(project, actors, objects, now) {
  const { box } = primitives(project.face);
  for (const p of actors) {
    if (!Number.isFinite(p.y)) continue;
    if (p.kind === "player") {
      drawBody(box, p, seatColor(p.seat));
      continue;
    }
    const yaw = (p.yaw || 0) * deg,
      s = Math.sin(yaw),
      c = Math.cos(yaw);
    const mesh = primitives(project.face, ([x, y, z]) => [
      p.x + x * c + z * s,
      p.y + y,
      p.z + z * c - x * s,
    ]);
    drawDrone(mesh, Math.floor(now / 80) % 2, "normal", p.lostFans || 0, tint);
  }
  for (const o of objects) {
    if (o.boxes?.length) {
      for (const b of o.boxes)
        box(
          o.x + b.x,
          (o.y || 0) + b.y,
          o.z + b.z,
          b.w,
          b.h,
          b.d,
          b.color ?? 0xc0c0c0,
        );
    } else
      box(
        o.x,
        o.y ?? 0.15,
        o.z,
        o.w ?? 0.28,
        o.h ?? 0.25,
        o.d ?? 0.28,
        o.color ?? 0xc0c0c0,
      );
  }
}

// The same packed buffers feed the native AC OS binding and the Wasm export.
export function packStage(scene, stones) {
  const tris = stageTriangles(scene, stones),
    packed = new Float32Array(tris.length * 12);
  let i = 0;
  for (const [a, b, c, ink] of tris) {
    packed.set(a, i);
    packed.set(b, i + 3);
    packed.set(c, i + 6);
    packed[i + 9] = ink >> 16;
    packed[i + 10] = (ink >> 8) & 255;
    packed[i + 11] = ink & 255;
    i += 12;
  }
  return packed;
}
export function cameraParameters(eye, width, height) {
  return new Float32Array([
    width,
    height,
    height / (2 * Math.tan((65 * deg) / 2)),
    near,
    eye.x,
    eye.y,
    eye.z,
    Math.sin(eye.yaw * deg),
    Math.cos(eye.yaw * deg),
    Math.sin(eye.pitch * deg),
    Math.cos(eye.pitch * deg),
  ]);
}
export function submitBatch(data, count, triangle) {
  for (let i = 0, end = count * 12; i < end; i += 12)
    triangle(
      data[i],
      data[i + 1],
      data[i + 2],
      data[i + 3],
      data[i + 4],
      data[i + 5],
      data[i + 6],
      data[i + 7],
      data[i + 8],
      data[i + 9],
      data[i + 10],
      data[i + 11],
    );
}
