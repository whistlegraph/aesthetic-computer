import { readFile } from "node:fs/promises";
import { wasmProjector } from "../../../rax/wasm/project.mjs";
import {
  packStage,
  projection,
  drawOccupants,
  cameraParameters,
  submitBatch,
} from "../../../rax/spectator-scene.mjs";
import { flagstones } from "../../../rax/flagstones.mjs";
import { bowlHeight, BOWL_COURT } from "../../../rax/skate-bowl.mjs";

export const portrait = { width: 360, height: 640 };
export const landscape = { width: 640, height: 360 };
export const { width, height } = portrait;

// The landscape shot gives the host room to skate. Pan toward nearby
// players and back up for a group, never letting a distant drone set the zoom.
export function wideCamera(half) {
  let prev;
  return (player, actors, seconds) => {
    const { x: px, y: py, z: pz } = player;
    const dt = seconds - prev?.time;
    const cut = !prev || prev.seat !== player.seat || dt > .5 || dt < 0 ||
      Math.hypot(px - prev.px, py - prev.py, pz - prev.pz) > 3;
    const ease = (from, to, rate) => cut ? to : to + (from - to) * Math.exp(-rate * dt);
    const wrap = angle => Math.atan2(Math.sin(angle), Math.cos(angle));
    const clamp = (n, lo, hi) => Math.min(hi, Math.max(lo, n));
    let dx = 0, dy = 0, dz = 0, mix = 0, span = 0;
    for (const other of actors) {
      if (other.kind !== "player" || other.seat === player.seat) continue;
      const x = other.x - px, y = other.y - py, z = other.z - pz;
      const distance = Math.hypot(x, y, z);
      const weight = clamp((7 - distance) / 2, 0, 1);
      dx += x * weight; dy += y * weight; dz += z * weight;
      mix += weight;
      span = Math.max(span, distance * weight);
    }
    // Bound trailing distance even on a fast jump. Pan toward a group at
    // the same rate we pull back, independently of the host's movement.
    const follow = (from, to, lag) => to + clamp(ease(from, to, 14) - to, -lag, lag);
    const ax = follow(prev?.ax, px, .28), ay = follow(prev?.ay, py, .17);
    const az = follow(prev?.az, pz, .28);
    const group = .5 / Math.max(1, mix);
    const panX = ease(prev?.panX, dx * group, 3);
    const panY = ease(prev?.panY, clamp(dy * group, -.65, .65), 3);
    const panZ = ease(prev?.panZ, dz * group, 3);
    const cx = ax + panX, cy = ay - .80 + panY, cz = az + panZ;
    const radius = ease(prev?.radius, 3.65 + .44 * Math.sin(.37 * seconds) + .83 * span, 3);
    const facing = (player.yaw || 0) * Math.PI / 180;
    const front = facing + .80 * Math.cos(seconds * .24);
    const inward = Math.atan2(-cx, -cz);
    const bank = clamp((Math.hypot(cx, cz) / half - .36) / .4, 0, 1);
    const limit = Math.PI - bank * 2.46;
    const desired = inward + clamp(wrap(front - inward), -limit, limit);
    const turn = cut ? 0 : wrap(desired - prev.angle);
    const angle = cut ? desired : prev.angle + clamp(turn * (1 - Math.exp(-dt * 3)), -dt * 1.4, dt * 1.4);
    const x = cx + Math.sin(angle) * radius, z = cz + Math.cos(angle) * radius;
    const floor = bowlHeight(Math.min(half, Math.hypot(x,z)), 0, half);
    // Lift with the skater so the landing stays visible over the lip.
    const rise = ease(prev?.rise, span * .34 + clamp((py - 1.7) * .5, 0, 2.2), 3);
    const y = Math.max(floor + .85, cy + .85 + .46 * Math.sin(seconds * .29) + rise);
    const lead = ease(prev?.lead, .26 * Math.cos(.24 * seconds) * (1 - Math.min(1, mix)), 4);
    prev = {time:seconds, seat:player.seat, px, py, pz, ax, ay, az,
      panX, panY, panZ, radius, rise, angle, lead};
    return {x,y,z, yaw:wrap(angle + Math.PI + lead) * 180 / Math.PI,
      pitch:Math.atan2(cy - y, radius) * 180 / Math.PI};
  };
}

export async function camera(stage, onPose, framing = "orbit") {
  const wide = framing === "wide" ? wideCamera(stage.half) : null;
  const directed = framing === "portrait";
  const { width, height } = wide ? landscape : portrait;
  const prepare = await wasmProjector(
    await readFile(new URL("../../../rax/wasm/project.wasm", import.meta.url)),
  );
  const floor = (x, z) => bowlHeight(x, z, stage.half);
  const stones = flagstones(stage.half, floor, { court: BOWL_COURT });
  const project = prepare(packStage(stage, stones));
  const pixels = new Uint32Array(width * height),
    depth = new Float32Array(pixels.length);
  const sky = new Uint32Array(pixels.length);
  for (let y = 0; y < height; y++) {
    const k = Math.min(1, y / (height * 270 / 640));
    sky.fill(
      0xff000000 |
        ((241 - 90 * k) << 16) |
        ((160 + 27 * k) << 8) |
        (84 + 171 * k),
      y * width,
      (y + 1) * width,
    );
  }

  // Clip to the viewport. Both the Wasm stage and JS actors emit screen
  // triangles with the same projected depth, so one depth buffer suffices.
  function triangle(ax, ay, az, bx, by, bz, cx, cy, cz, r, g, b) {
    const l = Math.max(0, Math.ceil(Math.min(ax, bx, cx))),
      t = Math.max(0, Math.ceil(Math.min(ay, by, cy)));
    const right = Math.min(width - 1, Math.max(ax, bx, cx)),
      bottom = Math.min(height - 1, Math.max(ay, by, cy));
    if (l > right || t > bottom) return;
    const area = (bx - ax) * (cy - ay) - (cx - ax) * (by - ay);
    if (Math.abs(area) < 1e-6) return;
    const ux = (cy - ay) / area,
      uy = (ax - cx) / area,
      vx = (ay - by) / area,
      vy = (bx - ax) / area;
    const color = 0xff000000 | (b << 16) | (g << 8) | r;
    for (let y = t; y <= bottom; y++) {
      let u = (l - ax) * ux + (y - ay) * uy,
        v = (l - ax) * vx + (y - ay) * vy;
      for (
        let x = l, i = y * width + l;
        x <= right;
        x++, i++, u += ux, v += vx
      ) {
        if (u < -1e-7 || v < -1e-7 || u + v > 1.0000001) continue;
        const z = az + u * (bz - az) + v * (cz - az);
        if (z < depth[i]) {
          depth[i] = z;
          pixels[i] = color;
        }
      }
    }
  }

  const scope = { station: {} };
  if (directed) {
    // Share the full client's front, shoulder and tracking shots without
    // loading a browser. Legacy station installations only need the orbit.
    const { installLiveShot } = await import("./live-shot.mjs");
    installLiveShot(scope);
  }
  let focus;
  function viewpoint(host, seconds) {
    if (host && directed) {
      scope.station.subject = host.seat;
      const shot = scope.liveShot(host, seconds, stage.half, bowlHeight);
      // The spectator has a fixed lens. Dolly along the cleared sightline
      // for the face shot, then ease back out for the over-shoulder pass.
      const push = 0.64 * shot.faceWeight;
      shot.x += (shot.lx - shot.x) * push;
      shot.y += (shot.ly + 0.36 - shot.y) * push;
      shot.z += (shot.lz - shot.z) * push;
      return shot;
    }
    const target = host || { x: 0, y: 2, z: 0 };
    if (!focus || Math.hypot(focus.x - target.x, focus.z - target.z) > 3)
      focus = { ...target };
    for (const k of ["x", "y", "z"]) focus[k] += (target[k] - focus[k]) * 0.26;
    const angle = wide ? 1.45 - seconds * .15 : seconds * .21,
      radius = host ? 4.6 : 17;
    const x = focus.x + radius * Math.sin(angle),
      z = focus.z + radius * Math.cos(angle);
    const y = Math.max(
      focus.y + (host ? 1 + 0.55 * Math.cos(seconds * 0.38) : 11),
      floor(x, z) + 1.7,
      Math.hypot(x, z) > 13 ? 6 : 0,
    );
    const dx = target.x - x,
      dz = target.z - z;
    return {
      x,
      y,
      z,
      yaw: (Math.atan2(dx, dz) * 180) / Math.PI,
      pitch:
        (Math.atan2(target.y - 0.77 - y, Math.hypot(dx, dz)) * 180) / Math.PI,
    };
  }
  return (host, actors, objects, seconds) => {
    const eye = host && wide ? wide(host, actors, seconds) : viewpoint(host, seconds);
    onPose?.(eye);
    pixels.set(sky);
    depth.fill(Infinity);
    const batch = project(cameraParameters(eye, width, height));
    submitBatch(batch, batch.length / 12, triangle);
    const view = projection(eye, width, height, triangle);
    drawOccupants(view, actors, objects, seconds * 1000);
    return Buffer.from(pixels.buffer);
  };
}
