// Rax's procedural player mesh, shared with the AC handle preview.
// All coordinates are in model space. Inks are packed 0xRRGGBB values.
const softLen = (x, y, z) => Math.sqrt(x * x + y * y + z * z);
const sdOval = (p, c, r) => { const x = p[0] - c[0], y = p[1] - c[1], z = p[2] - c[2], k0 = softLen(x / r[0], y / r[1], z / r[2]), k1 = softLen(x / (r[0] * r[0]), y / (r[1] * r[1]), z / (r[2] * r[2])); return k1 > 1e-9 ? (k0 * (k0 - 1)) / k1 : -Math.min(r[0], r[1], r[2]); };
// (A tube from a to b, ra round at a and rb at b, with round ends.)
const sdTube = (p, a, b, ra, rb) => { const bx = b[0] - a[0], by = b[1] - a[1], bz = b[2] - a[2], px = p[0] - a[0], py = p[1] - a[1], pz = p[2] - a[2], h = Math.max(0, Math.min(1, (px * bx + py * by + pz * bz) / (bx * bx + by * by + bz * bz))); return softLen(px - bx * h, py - by * h, pz - bz * h) - (ra + (rb - ra) * h); };
// (A box of half-sizes `half` with its edges rounded `r`.)
const sdPillow = (p, c, half, r) => { const qx = Math.abs(p[0] - c[0]) - half[0] + r, qy = Math.abs(p[1] - c[1]) - half[1] + r, qz = Math.abs(p[2] - c[2]) - half[2] + r; return softLen(Math.max(qx, 0), Math.max(qy, 0), Math.max(qz, 0)) + Math.min(Math.max(qx, qy, qz), 0) - r; };
const smin = (a, b, k) => { const h = Math.max(k - Math.abs(a - b), 0) / k; return Math.min(a, b) - (h * h * k) / 4; };
// (The light a soft part is shaded by, in its own frame: from above and a little in front, as a box's faces are tinted.)
const SOFT_LIGHT = [0.25, 1, -0.45].map((v, _, l) => v / Math.hypot(...l));
// A part's skin: rings of `sides` corners round the line from a to b (both inside it), `along` more rings between its ends.
const swell = (sdf, a, b, sides = 8, along = 0) => {
  const W = [b[0] - a[0], b[1] - a[1], b[2] - a[2]], wl = softLen(...W), w = W.map((v) => v / wl);
  const ref = Math.abs(w[1]) < 0.9 ? [0, 1, 0] : [0, 0, 1], U0 = [ref[1] * w[2] - ref[2] * w[1], ref[2] * w[0] - ref[0] * w[2], ref[0] * w[1] - ref[1] * w[0]], ul = softLen(...U0), u = U0.map((v) => v / ul);
  const v = [w[1] * u[2] - w[2] * u[1], w[2] * u[0] - w[0] * u[2], w[0] * u[1] - w[1] * u[0]];
  const rows = [[0, 0], [0, Math.PI / 4], [0, Math.PI / 2], ...Array.from({ length: along }, (_, k) => [(k + 1) / (along + 1), Math.PI / 2]), [1, Math.PI / 2], [1, (3 * Math.PI) / 4], [1, Math.PI]];
  const at = (o, d, t) => [o[0] + d[0] * t, o[1] + d[1] * t, o[2] + d[2] * t];
  const cast = (o, d) => {
    let t = 0; const step = 0.006;
    while (t < 2 && sdf(at(o, d, t)) < 0) t += step;
    let lo = Math.max(0, t - step), hi = t;
    for (let k = 0; k < 12; k++) { const m = (lo + hi) / 2; if (sdf(at(o, d, m)) < 0) lo = m; else hi = m; }
    const p = at(o, d, (lo + hi) / 2), e = 0.002;
    const n = [sdf([p[0] + e, p[1], p[2]]) - sdf([p[0] - e, p[1], p[2]]), sdf([p[0], p[1] + e, p[2]]) - sdf([p[0], p[1] - e, p[2]]), sdf([p[0], p[1], p[2] + e]) - sdf([p[0], p[1], p[2] - e])], nl = softLen(...n) || 1;
    return { p, n: n.map((c) => c / nl) };
  };
  const ring = rows.map(([s, phi]) => {
    const o = at(a, W, s), c = Math.cos(phi), sn = Math.sin(phi);
    if (sn < 1e-6) return [cast(o, w.map((x) => -x * c))];
    return Array.from({ length: sides }, (_, j) => { const th = (j / sides) * Math.PI * 2, ct = Math.cos(th), st = Math.sin(th); return cast(o, [0, 1, 2].map((i) => -w[i] * c + (u[i] * ct + v[i] * st) * sn)); });
  });
  return ring;
};

export { sdOval, sdTube, smin, SOFT_LIGHT, swell };

export function createSwathe(tint) {
  // Draws a skin (`swell`) in `paint(p)`'s colour at each corner (or one colour), shaded, moved by `off`.
  return (tri, skin, paint, off = [0, 0, 0]) => {
    const ink = (q) => { const base = typeof paint === 'function' ? paint(q.p) : paint, d = q.n[0] * SOFT_LIGHT[0] + q.n[1] * SOFT_LIGHT[1] + q.n[2] * SOFT_LIGHT[2]; return tint(base, Math.min(1, 0.7 + 0.34 * Math.max(0, d))); };
    const corner = skin.map((row) => row.map((q) => ({ p: [q.p[0] + off[0], q.p[1] + off[1], q.p[2] + off[2]], c: ink(q) })));
    for (let r = 0; r + 1 < corner.length; r++) {
      const A = corner[r], B = corner[r + 1], n = Math.max(A.length, B.length);
      for (let j = 0; j < n; j++) {
        const k = (j + 1) % n;
        if (A.length === 1) tri(A[0].p, B[k].p, B[j].p, [A[0].c, B[k].c, B[j].c]);
        else if (B.length === 1) tri(A[j].p, A[k].p, B[0].p, [A[j].c, A[k].c, B[0].c]);
        else { tri(A[j].p, A[k].p, B[k].p, [A[j].c, A[k].c, B[k].c]); tri(A[j].p, B[k].p, B[j].p, [A[j].c, B[k].c, B[j].c]); }
      }
    }
  };
}

export function avatarParts(LEG = [0.37, 0.37], ARM = [0.3, 0.28]) {
  // 🧸 The parts' shapes, in their own frames as the boxes were (the trunk and the head standing on the ground, a limb's bones along +z from their joints, round ends at the joints so a knee or an elbow is a soft bend; the hand a mitten with a thumb, on a cuff).
  const softTorso = (p) => smin(smin(sdOval(p, [0, 1.08, 0], [0.2, 0.21, 0.13]), sdOval(p, [0, 0.86, 0], [0.18, 0.17, 0.125]), 0.1), smin(sdTube(p, [-0.17, 1.2, 0], [0.17, 1.2, 0], 0.095, 0.095), sdTube(p, [0, 1.2, 0], [0, 1.34, 0], 0.07, 0.065), 0.06), 0.08);
  const softHead = (p) => smin(sdOval(p, [0, 1.59, 0], [0.21, 0.21, 0.18]), smin(sdOval(p, [-0.075, 1.82, 0], [0.11, 0.08, 0.15]), sdOval(p, [0.075, 1.82, 0], [0.11, 0.08, 0.15]), 0.03), 0.06);
  const softHand = (p) => smin(smin(sdOval(p, [0, 0.03, 0], [0.08, 0.12, 0.075]), sdTube(p, [0.035, -0.01, 0.01], [0.085, 0.05, 0.01], 0.032, 0.028), 0.03), sdTube(p, [0, -0.09, -0.035], [0, -0.12, -0.035], 0.06, 0.06), 0.04);
  return {
    torso: swell(softTorso, [0, 0.8, 0], [0, 1.3, 0], 10, 3),
    head: swell(softHead, [0, 1.46, 0], [0, 1.8, 0], 10, 1),
    limb: swell((p) => sdTube(p, [0, -0.07, 0], [0, -0.39, 0], 0.07, 0.06), [0, -0.07, 0], [0, -0.39, 0]),
    thigh: swell((p) => sdTube(p, [0, 0, 0], [0, 0, LEG[0]], 0.095, 0.075), [0, 0, 0], [0, 0, LEG[0]]),
    shin: swell((p) => sdTube(p, [0, 0, 0], [0, 0, LEG[1]], 0.075, 0.06), [0, 0, 0], [0, 0, LEG[1]]),
    upperArm: swell((p) => sdTube(p, [0, 0, 0], [0, 0, ARM[0]], 0.072, 0.06), [0, 0, 0], [0, 0, ARM[0]]),
    forearm: swell((p) => sdTube(p, [0, 0, 0], [0, 0, ARM[1]], 0.06, 0.05), [0, 0, 0], [0, 0, ARM[1]]), // (under the wrist's face, which stands WRIST.proud off this line: kept well inside it)
    shoe: swell((p) => sdPillow(p, [0, 0.045, 0.045], [0.065, 0.045, 0.135], 0.04), [0, 0.045, -0.04], [0, 0.045, 0.13]),
    fist: swell(p => smin(sdOval(p, [0,.025,0], [.085,.077,.08]), sdOval(p, [.060,-.003,.023], [.037,.049,.045]), .018), [0,-.054,0], [0,.095,0], 8, 3),
    hand: swell(softHand, [0, -0.11, -0.025], [0, 0.08, 0], 8, 3),
  };
}

export function avatarPaint(inks) {
  const inkAt = t => inks[Math.max(0, Math.min(inks.length - 1, Math.floor(t * inks.length)))];
  return {
    color: inkAt(0),
    armInk: inkAt(0.25),
    endInk: inkAt(0.75),
    centerInk: inkAt(0.5),
    torsoInk: p => inkAt((1.43 - p[1]) / 0.8),
    faceInk: p => inkAt(0.5 + p[0] / 0.42),
    handInk: p => inkAt((0.13 - p[1]) / 0.27),
  };
}

export function lightMouth(center) {
  return (center >> 16) * .3 + ((center >> 8) & 255) * .59 + (center & 255) * .11 < 90;
}

// Gaze spans -3 to 3. Convergence draws both pupils toward the nose in three steps.
// Zero eye height leaves just the mouth, including during a blink.
export function avatarFace(rect, xStep, yStep, h, mouth, light, eye = 0x181818, pupil = 0xffffff, converge = 0) {
  const bottom = 1.59 + (.07 - h) / 2;
  if (h > 0) for (const left of [-.14, .05]) {
    rect(left, bottom, .19, .09, h, eye);
    if (h > .012) {
      const size = Math.min(.022, h - .008);
      const gaze = xStep * (1 - converge / 3) + (left < 0 ? converge : -converge);
      const x = left + (.09 - size) / 2 + gaze / 3 * ((.09 - size) / 2 - .004);
      const y = bottom + (h - size) / 2 + yStep / 3 * ((h - size) / 2 - .004);
      rect(x, y, .192, size, size, pupil);
    }
  }
  if (typeof mouth === 'number') {
    const gape = .014 + .019 * mouth, width = .124 - .007 * mouth;
    rect(-width/2, 1.537-gape, .19, width, gape, 0x321d30);
    if (mouth >= 2) rect(-width*.31, 1.538-gape, .192, width*.62, gape*.23, 0xdb827f);
    return;
  }
  // A tiny stepped curve below the eyes. The corners move up to
  // smile or down to pout. Keep the marks legible on dark handles.
  const ink = light ? 0xffe5ee : 0x301d31;
  const line = (width, y, height, color = ink, z = .19) =>
    rect(-width / 2, y, z, width, height, color);
  const corners = (x, y, size) => {
    rect(-x-size, y, .19, size, size, ink);
    rect(x, y, .19, size, size, ink);
  };
  switch (mouth) {
    case 'smile':
      line(.084, 1.493, .023);
      corners(.041, 1.512, .024);
      break;
    case 'grin':
      line(.126, 1.488, .038);
      corners(.062, 1.516, .03);
      line(.108, 1.506, .02, 0xfffaf5, .192);
      break;
    case 'frown':
      line(.082, 1.516, .023);
      corners(.04, 1.497, .023);
      break;
    case 'wince':
      line(.156, 1.496, .049);
      line(.122, 1.51, .02, 0xfffaf5, .192);
      break;
    case 'cheer':
      corners(.073, 1.525, .029);
      line(.148, 1.496, .045, 0x301d31);
      line(.108, 1.474, .022, 0x301d31);
      line(.13, 1.52, .021, 0xfffaf5, .192);
      line(.08, 1.478, .02, 0xff829e, .192);
      break;
    case 'gasp':
    case 'talk': {
      const width = mouth === 'talk' ? .096 : .078;
      const y = mouth === 'talk' ? 1.492 : 1.46;
      if (light) line(width + .02, y - .01, 1.554 - y);
      line(width, y, 1.544 - y, 0x301d31, .191);
      line(width * .65, y + .003, .019, 0xff829e, .192);
      break;
    }
    default: line(.106, 1.504, .022);
  }
}
