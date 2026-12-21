import { avatarParts, avatarPaint, avatarFace, lightMouth, createSwathe } from "./rax-avatar.mjs";
import { hairStyle, PalHair } from "./rax-hair.mjs";

// Pose two Rax meshes like purple-pals.svg. Shade each mesh once per
// palette and share vertices between triangles during the idle loop.
let parts;
const swathe = createSwathe((ink, light) =>
  [ink >> 16, ink >> 8 & 255, ink & 255].map(channel => channel * light));

export function handlePreview(canvas, sampleFrame, handle) {
  const ctx = canvas.getContext("2d");
  if (!ctx) { canvas.hidden = true; return () => {}; }
  parts ??= avatarParts();
  const { width, height } = canvas;
  const frame = ctx.createImageData(width, height);
  const depth = new Float32Array(width * height);
  const style = hairStyle(handle);
  const topY = 2.06 + (style?.lift ?? 0) * 1.6;
  const scale = height / (topY + .07);
  let alpha = 255;
  const project = ([x, y, z]) => [width / 2 + x * scale, (topY - y + z * 0.09) * scale, z];

  // Interpolate the three shaded vertex colors at each visible pixel.
  function triangle(a, b, c, [ca, cb, cc]) {
    const [ax, ay, az] = a, [bx, by, bz] = b, [cx, cy, cz] = c;
    const area = (bx - ax) * (cy - ay) - (cx - ax) * (by - ay);
    if (Math.abs(area) < 1e-6) return;
    const left = Math.max(0, Math.ceil(Math.min(ax, bx, cx)));
    const right = Math.min(width - 1, Math.floor(Math.max(ax, bx, cx)));
    const top = Math.max(0, Math.ceil(Math.min(ay, by, cy)));
    const bottom = Math.min(height - 1, Math.floor(Math.max(ay, by, cy)));
    for (let y = top; y <= bottom; y++) {
      for (let x = left; x <= right; x++) {
        const v = ((x - ax) * (cy - ay) - (y - ay) * (cx - ax)) / area;
        const w = ((bx - ax) * (y - ay) - (by - ay) * (x - ax)) / area;
        const u = 1 - v - w;
        if (u < -1e-6 || v < -1e-6 || w < -1e-6) continue;
        const i = y * width + x, z = u * az + v * bz + w * cz;
        if (z <= depth[i]) continue;
        depth[i] = z;
        for (let k = 0; k < 3; k++) frame.data[4 * i + k] = u * ca[k] + v * cb[k] + w * cc[k];
        frame.data[4 * i + 3] = alpha;
      }
    }
  }

  function mesh(shape, paint) {
    const vertices = new Map(), faces = [];
    swathe((a, b, c, colors) => {
      for (const p of [a, b, c]) if (!vertices.has(p)) vertices.set(p, vertices.size);
      faces.push([vertices.get(a), vertices.get(b), vertices.get(c), colors]);
    }, shape, paint);
    const points = [...vertices.keys()];
    return pose => {
      const posed = points.map(p => project(pose(p)));
      for (const [a, b, c, colors] of faces) triangle(posed[a], posed[b], posed[c], colors);
    };
  }

  // Keep the same springs through palette changes. The card uses the game's
  // CPU simulation, so opening it doesn't require a WebGPU device.
  function hairMesh(style) {
    const hair = new PalHair(null, style);
    const { mesh, bindings } = style;
    const fixed = mesh.length / 6 - bindings.length;
    const vertices = new Map(), offsets = [], faces = [];
    function index(i) {
      // Coincident points can be attached to different moving guides.
      const key = [mesh[i], mesh[i+1], mesh[i+2], bindings[i/6 - fixed]].join();
      if (!vertices.has(key)) vertices.set(key, offsets.push(i) - 1);
      return vertices.get(key);
    }
    const rgb = i => [mesh[i+3]*255, mesh[i+4]*255, mesh[i+5]*255];
    for (let i = 0; i < mesh.length; i += 18) {
      faces.push([index(i), index(i+6), index(i+12), [rgb(i), rgb(i+6), rgb(i+12)]]);
    }
    return (head, t, x, y, tilt) => {
      const points = reduced.matches ? mesh : hair.pose(t * 1000, handle, {x, y, z: 0}, 0, 0, -tilt);
      const posed = offsets.map(i => project(head([points[i], points[i+1], points[i+2]])));
      for (const [a, b, c, colors] of faces) triangle(posed[a], posed[b], posed[c], colors);
    };
  }
  const drawHair = style && hairMesh(style);

  function pal(ink, shoe) {
    return {
      light: lightMouth(ink.centerInk),
      head: mesh(parts.head, ink.faceInk), torso: mesh(parts.torso, ink.torsoInk),
      arm: mesh(parts.upperArm, ink.armInk), forearm: mesh(parts.forearm, ink.endInk),
      hand: mesh(parts.hand, ink.handInk), thigh: mesh(parts.thigh, ink.color),
      shin: mesh(parts.shin, ink.endInk), foot: mesh(parts.shoe, shoe),
    };
  }

  // Model bones run along +Z. Rotate their circular sections into the plane
  // perpendicular to each limb, including when a knee comes toward the camera.
  function bone(draw, length, [x, y, z = 0], [ex, ey, ez = 0]) {
    const dx = ex - x, dy = ey - y, dz = ez - z;
    const flat = Math.hypot(dx, dy), size = Math.hypot(flat, dz);
    const c = dx / flat, s = dy / flat;
    draw(([u, v, t]) => {
      const along = flat * t / length - v * dz / size;
      return [x + c * along - s * u, y + s * along + c * u, z + dz * t / length + v * flat / size];
    });
  }
  // Solve for a knee or elbow between two fixed endpoints. The unused
  // reach goes into the bend, so the hands can stay clasped as weight shifts.
  function joint([x, y], [ex, ey], upper, lower, bend, depth) {
    const dx = ex - x, dy = ey - y, d = Math.hypot(dx, dy);
    const along = (upper ** 2 - lower ** 2 + d ** 2) / (2 * d);
    const out = Math.sqrt(Math.max(0, upper ** 2 - along ** 2));
    return [x + (dx * along - dy * bend * out) / d,
      y + (dy * along + dx * bend * out) / d, depth * out * Math.sqrt(1 - bend * bend)];
  }
  function arm(p, shoulder, elbow, wrist, grip) {
    bone(p.arm, .3, shoulder, elbow);
    bone(p.forearm, .28, elbow, wrist);
    const target = grip || wrist, base = grip ? wrist : elbow;
    const angle = Math.atan2(target[0] - base[0], target[1] - base[1]);
    const s = Math.sin(angle), c = Math.cos(angle);
    p.hand(([x, y, z]) => [wrist[0] + c * x + s * (y + .06), wrist[1] - s * x + c * (y + .06), z + .03]);
  }
  function reach(p, shoulder, grip, side) {
    const wrist = [grip[0] - side * .13, grip[1]];
    arm(p, shoulder, joint(shoulder, wrist, .3, .28, -.22 * side, -1), wrist, grip);
  }
  function leg(p, hip, ankle, bend, angle = 0) {
    const knee = joint(hip, ankle, .37, .37, bend, 1);
    bone(p.thigh, .37, hip, knee);
    bone(p.shin, .37, knee, ankle);
    const s = Math.sin(angle), c = Math.cos(angle);
    p.foot(([x, y, z]) => [ankle[0] + c * x - s * (y - .065), ankle[1] + s * x + c * (y - .065), z + .02]);
  }
  // A modal dialog also receives pointer events over its backdrop. Keeping
  // the listeners on the dialog lets them go away with the card.
  const dialog = canvas.closest("dialog");
  let pointer, lookX = 0, lookY = 0;
  dialog.addEventListener("pointermove", event => {
    if (event.pointerType !== "touch") pointer = [event.clientX, event.clientY];
  }, { capture: true, passive: true });
  dialog.addEventListener("pointerleave", () => { pointer = null; });

  function face(head, t, mouth) {
    let dx = 0, dy = 0;
    if (pointer && !reduced.matches) {
      const [x, y] = project(head([0, 1.63, .19]));
      const rect = canvas.getBoundingClientRect();
      dx = pointer[0] - (rect.left + x * rect.width / width);
      dy = rect.top + y * rect.height / height - pointer[1];
    }
    const distance = Math.max(32, Math.hypot(dx, dy));
    lookX += (dx / distance - lookX) * .42;
    lookY += (dy / distance - lookY) * .42;
    if (reduced.matches) lookX = lookY = 0;
    function rect(x, y, z, w, h, ink) {
      const color = [ink >> 16, ink >> 8 & 255, ink & 255];
      const a = project(head([x, y, z])), b = project(head([x + w, y, z]));
      const c = project(head([x + w, y + h, z])), d = project(head([x, y + h, z]));
      triangle(a, b, c, [color, color, color]);
      triangle(a, c, d, [color, color, color]);
    }
    const blink = !reduced.matches && t % 4.2 > 4.07;
    avatarFace(rect, Math.round(lookX * 3), Math.round(lookY * 3),
      style?.hideEyes ? 0 : blink ? .012 : .07, mouth, player.light, 0x120c21, 0xfffff4);
  }

  function body(p, x, y, lean, t, mouth) {
    const s = Math.sin(lean), c = Math.cos(lean);
    const pose = ([u, v, z = 0]) => [x + c * u + s * (v - .76), y + c * (v - .76) - s * u, z];
    p.torso(pose);
    const [nx, ny] = pose([0, 1.36]);
    const tilt = lean * .55;
    const head = ([u, v, z]) => [nx + u * Math.cos(tilt) + (v - 1.36) * Math.sin(tilt),
      ny + (v - 1.36) * Math.cos(tilt) - u * Math.sin(tilt), z];
    p.head(head);
    if (p === player) {
      drawHair?.(head, t, nx, ny, tilt);
      face(head, t, mouth);
    }
    return { left: pose([-.19, 1.21]), right: pose([.19, 1.21]) };
  }

  const friend = pal(avatarPaint([0xe4d9ff]), 0xc7baff);
  let player, colors, palette;
  function draw(t) {
    const bump = sampleFrame(t);
    const key = colors.join("");
    if (key !== palette) {
      player = pal(avatarPaint(colors.map(hex => parseInt(hex.slice(1), 16))), 0x23262f);
      palette = key;
    }
    depth.fill(-Infinity);
    frame.data.fill(0);
    const beat = t % 5;
    const ease = (a, b) => {
      const u = Math.min(1, Math.max(0, (beat - a) / (b - a)));
      return u * u * (3 - 2 * u);
    };
    // Plant the raised foot, dip, lean back, then release. The left pal
    // follows a beat later, stepping toward the pull before settling back.
    const plant = ease(1.48, 2.08) - ease(3.65, 4.48);
    const dip = ease(1.92, 2.19) - ease(2.19, 2.51);
    const pull = ease(2.13, 2.68) - ease(3.04, 3.89);
    const follow = ease(2.39, 2.99) - ease(3.32, 4.28);
    const step = ease(2.56, 3.07) - ease(3.64, 4.27);
    const breath = Math.sin(beat * 4 * Math.PI / 5);
    const x = -.65 + .123 * follow, y = .755 + .014 * breath - .066 * follow + .042 * bump;
    const fx = .57 + .158 * pull, fy = .78 + .019 * breath - .075 * plant - .062 * dip;
    const grip = [-.066 + .255 * pull + .085 * follow, 1.19 + .015 * breath - .105 * plant - .07 * dip + .053 * pull + .022 * bump];

    alpha = 255;
    const left = body(player, x, y, -.09 + .024 * breath + .30 * follow, t, follow > .5 ? "grin" : "smile");
    leg(player, [x - .1, y], [-1.005, .09], .16);
    leg(player, [x + .1, y], [-.425 + .18 * step, .09 + .09 * Math.sin(step * Math.PI)], .32);
    const swing = .78 + .05 * breath + .27 * (pull - follow);
    const elbow = [left.left[0] - .3 * Math.sin(swing), left.left[1] - .3 * Math.cos(swing)];
    arm(player, left.left, elbow, [elbow[0] - .28 * Math.sin(swing + .12), elbow[1] - .28 * Math.cos(swing + .12)]);
    reach(player, left.right, grip, 1);

    alpha = 148;
    const right = body(friend, fx, fy, -.045 - .09 * dip + .35 * pull);
    leg(friend, [fx - .1, fy], [.28, .09], -.18);
    leg(friend, [fx + .1, fy], [1.25 - .17 * plant, .57 - .48 * plant + .04 * breath * (1 - plant)],
      -.93 + 1.21 * plant, 1.22 * (1 - plant));
    reach(friend, right.left, grip, -1);
    // The free arm waves, then swings down to counterbalance the tug.
    const wave = beat < 1.6 ? Math.sin(beat * Math.PI / 1.6) * Math.sin(beat * Math.PI * 2.5) : 0;
    const upper = .87 + 1.42 * plant, lower = .88 - .74 * wave + 1.03 * plant + .31 * pull;
    const outside = [right.right[0] + .3 * Math.sin(upper), right.right[1] + .3 * Math.cos(upper)];
    arm(friend, right.right, outside, [outside[0] + .28 * Math.sin(lower), outside[1] + .28 * Math.cos(lower)]);
    ctx.putImageData(frame, 0, 0);
  }

  const reduced = matchMedia("(prefers-reduced-motion: reduce)");
  const start = performance.now();
  let tick = 0, last = 0;
  function animate(now) {
    tick = 0;
    if (!canvas.isConnected) return;
    if (reduced.matches) { draw(0); return; }
    if (now - last >= 1000 / 30) {
      last = now;
      draw(Math.max(0, now - start) / 1000);
    }
    tick = requestAnimationFrame(animate);
  }
  return next => {
    colors = next;
    draw(reduced.matches ? 0 : (performance.now() - start) / 1000);
    if (!reduced.matches && !tick) tick = requestAnimationFrame(animate);
  };
}
