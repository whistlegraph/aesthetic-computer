// Rax actor geometry shared by the browser renderer, Quest feed and AC OS.
// Emit local coordinates through the host's box and quad primitives.
export const COLORS = [
  0xff593b, 0x69bfff, 0xffd23f, 0x5ad17a, 0xc77dff, 0xff8fc7, 0x3fe0d0,
  0xff9f40,
];
export const seatColor = (seat) =>
  COLORS[((seat % COLORS.length) + COLORS.length) % COLORS.length];

export const FAN_SLOTS = [
  [-1, -1],
  [1, -1],
  [1, 1],
  [-1, 1],
];

export function drawDrone({ box, quad }, frame, phase, lostFans, tint) {
  const shell =
      {
        approach: 0x3788cf,
        resupply: 0xe2bc48,
        giving: 0xe2bc48,
        positioning: 0xe08034,
        attack: 0xc13a42,
        rebuild: 0xca7443,
      }[phase] || 0x2a2d3a,
    arm = 0x4a4f63,
    blade = frame & 1 ? 0xcfd6ea : 0x9aa3bd;
  box(0, 0, 0, 0.26, 0.09, 0.34, shell, tint(shell, 0.8), tint(shell, 1.2));
  if (phase === "attack") {
    for (const side of [-1, 1])
      box(
        side * 0.14,
        0.04,
        -0.025,
        0.065,
        0.05,
        0.23,
        tint(shell, 1.28),
        shell,
        0xdce7ea,
      );
    box(frame & 1 ? 0.05 : -0.05, 0.051, 0.035, 0.065, 0.009, 0.14, 0xe6d8c9);
  }
  const gap = (frame >> 2) / 15;
  box(
    0,
    0.02 + gap * 0.45,
    0.18 + gap * 0.8,
    0.08,
    0.05,
    0.04,
    phase === "attack"
      ? 0xff584d
      : phase === "giving" || phase === "resupply"
        ? 0xffec85
        : 0x65d9ff,
  ); // the eye, at the nose
  for (const [i, [sx, sz]] of FAN_SLOTS.entries()) {
    const x = sx * (0.24 + gap * 1.1),
      z = sz * (0.24 + gap * 1.1);
    box(x / 2, 0.01, z / 2, 0.05, 0.03, 0.05, arm, arm, arm);
    if (lostFans & (1 << i)) continue;
    box(x, 0.03, z, 0.06, 0.07, 0.06, arm, tint(arm, 0.8), arm);
    // The rotor: a thin cross, turned an eighth between the two frames.
    const a = frame & 1 ? Math.PI / 4 : 0,
      R = 0.15,
      w = 0.025,
      top = 0.075;
    for (const t of [a, a + Math.PI / 2]) {
      const c = Math.cos(t),
        s = Math.sin(t);
      const p = (u, v) => [x + c * u - s * v, top, z + s * u + c * v];
      quad(p(-R, -w), p(R, -w), p(R, w), p(-R, w), blade);
      quad(p(-R, w), p(R, w), p(R, -w), p(-R, -w), blade);
    }
  }
}

export function drawBody(box, p, color) {
  const feet = p.y - 1.7,
    yaw = ((p.yaw || 0) * Math.PI) / 180;
  const dim = (k) => Math.round(k * 0.45);
  const legs =
    (dim(color >> 16) << 16) |
    (dim((color >> 8) & 255) << 8) |
    dim(color & 255);
  box(p.x, feet + 0.45, p.z, 0.36, 0.9, 0.36, legs);
  box(p.x, feet + 1.15, p.z, 0.52, 0.5, 0.4, color);
  box(p.x, feet + 1.62, p.z, 0.34, 0.34, 0.34, 0xf2e0c8);
  box(
    p.x + Math.sin(yaw) * 0.2,
    feet + 1.64,
    p.z + Math.cos(yaw) * 0.2,
    0.2,
    0.1,
    0.2,
    0x10131c,
  );
}

// Each ring shares vertex colors along its seams. The lathed shell reflects a
// bright sky, a dark horizon, and the warm bounce from the ground below.
export const EYE_RADIUS = .18;
export function drawGuestEye({ quad }, segments = 28, paint = null) {
  const stops = [
    [0, 0x100e24], [.27, 0x080619], [.32, 0x21143b],
    [.33, 0x005e79], [.42, 0x25f2dd], [.53, 0x027698], [.55, 0x132039],
    [.59, 0xfffce0], [.65, 0xffeab3], [.68, 0x632608], [.72, 0xffa60a],
  ];
  const metal = [
    [-1, 0xfff597], [-.86, 0xffac0d], [-.61, 0x9d3b05], [-.32, 0xffba12],
    [-.16, 0xffdc48], [-.04, 0x9b4207], [.04, 0x672308], [.15, 0xec8105],
    [.38, 0xffbd0b], [.69, 0xffe253], [.9, 0xfff7ae], [1, 0xfffcdf],
  ];
  const gold = (x, y, z) => {
    const h = Math.min(1, y * .95 - x * .27 + z * .14);
    let i = 1;
    while (metal[i][0] < h) i++;
    const [low, a] = metal[i-1], [high, b] = metal[i];
    const t = (h - low) / (high - low);
    const shine = Math.pow(Math.max(0, -.59*x + .48*y + .65*z), 32);
    const channel = shift => {
      const c = ((a >> shift) & 255) * (1-t) + ((b >> shift) & 255) * t;
      return Math.round(c + (255-c) * shine);
    };
    return (channel(16) << 16) | (channel(8) << 8) | channel(0);
  };
  const bands = Math.ceil(segments / 2);
  for (let i = 1; i <= bands; i++) stops.push([.72 + (Math.PI - .72) * i / bands]);
  let previous;
  for (const [angle, ink] of stops) {
    const ring = [];
    for (let i = 0; i < segments; i++) {
      const a = i * 2 * Math.PI / segments;
      const x = Math.sin(angle) * Math.cos(a), y = Math.sin(angle) * Math.sin(a), z = Math.cos(angle);
      const point = [x * EYE_RADIUS, y * EYE_RADIUS, z * EYE_RADIUS];
      const glint = z > .9 && (Math.hypot(x + .19, y - .19) < .115 || Math.hypot(x - .23, y + .14) < .05);
      let color = glint ? 0xffffff : ink ?? gold(x, y, z);
      if (paint) {
        const [nx,ny,nz] = paint.normal;
        const dot = nx*x + ny*y + nz*z;
        const speckle = Math.sin(31*x+13*y) * Math.cos(29*y-17*z);
        if (dot > .76 + .14*speckle) color = dot > .94 && y > ny ? 0xff75b1 : paint.ink;
      }
      ring.push({point, color});
    }
    if (previous) for (let i = 0; i < segments; i++) {
      const j = (i + 1) % segments;
      const a = previous[i], b = ring[i], c = ring[j], d = previous[j];
      quad(a.point, b.point, c.point, d.point, [a.color, b.color, c.color, d.color]);
    }
    previous = ring;
  }
}

// A four-point catchlight, in the plane facing the viewer.
export function drawEyeStar({ quad }) {
  for (const x of [-1, 1]) for (const y of [-1, 1])
    quad([0,0,0], [.76*x,0,0], [.13*x,.13*y,0], [0,y,0], [0xffffff,0xffe668,0xfffdeb,0xffef99]);
}
