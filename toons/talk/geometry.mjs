// Column-major transforms. +Z faces the lens, +Y goes up.
const { sin, cos, PI, hypot } = Math;
const tau = 2 * PI;
export function local(x = 0, y = 0, z = 0, rx = 0, ry = 0, rz = 0, sx = 1, sy = sx, sz = sx) {
  const a = cos(rx), b = sin(rx), c = cos(ry), d = sin(ry), e = cos(rz), f = sin(rz);
  return [
    e * c * sx, f * c * sx, -d * sx, 0,
    (e * d * b - f * a) * sy, (f * d * b + e * a) * sy, c * b * sy, 0,
    (e * d * a + f * b) * sz, (f * d * a - e * b) * sz, c * a * sz, 0,
    x, y, z, 1,
  ];
}

export function product(a, b) {
  const c = new Float32Array(16);
  for (let i = 0; i < 16; i += 4) {
    for (let j = 0; j < 4; j++) {
      c[i + j] = a[j] * b[i] + a[j + 4] * b[i + 1] + a[j + 8] * b[i + 2] + a[j + 12] * b[i + 3];
    }
  }
  return c;
}
export function child(base, ...args) { return product(base, local(...args)); }
const minus = (a, b) => a.map((v, i) => v - b[i]);
const cross = ([x,y,z], [a,b,c]) => [y*c-z*b, z*a-x*c, x*b-y*a];
const unit = a => {
  const l = hypot(...a) || 1;
  return a.map(v => v / l);
};

// Oriented circles normal to a path, with a changing radius. The reference
// axis for each sweep is chosen so it never aligns with that path's tangent.
function sweep(curve, width, up = [0, 0, 1]) {
  return (u, v) => {
    const p = curve(u);
    const t = unit(minus(curve(u + 0.0001), curve(u - 0.0001)));
    const x = unit(cross(up, t)), y = cross(t, x);
    const a = tau * v, r = typeof width === "function" ? width(u) : width;
    return p.map((k, i) => k + r * (cos(a) * x[i] + sin(a) * y[i]));
  };
}

function mesh(fn, cols, rows) {
  const vertices = new Float32Array((cols + 1) * (rows + 1) * 8);
  const indices = new Uint16Array(cols * rows * 6);
  const ds = 0.0001;
  for (let i = 0, k = 0; i <= cols; i++) {
    const u = i / cols;
    for (let j = 0; j <= rows; j++) {
      const v = j / rows, a = i * (rows + 1) + j, b = a + rows + 1;
      const p = fn(u, v);
      const s = Math.min(1 - ds, Math.max(ds, u)), t = Math.min(1 - ds, Math.max(ds, v));
      const x = minus(fn(s + ds, t), fn(s - ds, t));
      const y = minus(fn(s, t + ds), fn(s, t - ds));
      vertices.set([...p, ...unit(cross(x, y)), u, v], a * 8);
      if (i < cols && j < rows) {
        indices.set([a, b, a + 1, a + 1, b, b + 1], k);
        k += 6;
      }
    }
  }
  return { vertices, indices };
}

function lathe(body) {
  return (u, v) => {
    const y = sin((v - 0.5) * PI), r = cos((v - 0.5) * PI);
    return body(r * sin(tau * u), y, r * cos(tau * u), tau * u);
  };
}
const sphere = lathe((x, y, z) => [x, y, z]);
export function form(name) {
  switch (name) {
    case "ball": return mesh(sphere, 32, 20);
    case "bead": return mesh(sphere, 16, 10);
    case "ear": return mesh(lathe((x, y, z) => [x * (0.8 - 0.36 * y),
      y - 1, z * (0.62 - 0.16 * y) + 0.16 * y * y]), 36, 20);
    case "tuft": return mesh(lathe((x, y, z) => {
      const k = (1.05 - y) ** 0.64;
      return [x * k, y + 1, z * k - 0.49 * (y + 1) ** 2];
    }), 24, 16);
    case "nose": return mesh(lathe((x, y, z) => [x * (1 + y * 0.32), y, z]), 32, 20);
    case "cuff": return mesh(sweep(u => [cos(tau * u), sin(tau * u), 0], 0.221), 56, 16);
    case "brow": return mesh(sweep(u => [u * 2 - 1, 0.4 * sin(PI * u), 0],
      u => 0.18 * (0.03 + sin(PI * u) ** 0.48)), 20, 10);
    case "tail": return mesh(sweep(u => [0, 1.14 * u * u, -1.31 * u],
      u => 0.066 + 0.172 * sin(PI * u) ** 0.7, [1, 0, 0]), 36, 14);
    case "ribbon": return mesh((u,v) => [v * 2 - 1, 0.13 * sin(v * PI),
      -u * (1 - 0.1 * (1 - Math.abs(2 * v - 1)))], 36, 8);
    case "star": return mesh(lathe((x, y, z, a) => {
      const k = 0.76 + 0.22 * cos(5 * a);
      return [x * k, z * k, 0.39 * y];
    }), 60, 14);
    case "knot": return mesh(sweep(u => {
      const a = tau * u, r = 1 + 0.32 * cos(3 * a);
      return [r * cos(2 * a), r * sin(2 * a), -0.45 * sin(3 * a)];
    }, 0.144), 156, 18);
    case "wave": return mesh(sweep(u => {
      const a = tau * u, r = 1 + 0.104 * cos(5 * a);
      return [r * cos(a), r * sin(a), 0.184 * sin(5 * a)];
    }, 0.041), 172, 14);
    case "hoop": return mesh(sweep(u => [cos(tau * u), sin(tau * u), 0], 0.089), 108, 18);
    case "stick": return mesh((u, v) => {
      const a = v * tau, t = (u - 0.5) * PI, r = 0.072 * Math.max(0, cos(t)) ** 0.21;
      return [Math.sign(t) * Math.abs(sin(t)) ** 0.7, r * sin(a), r * cos(a)];
    }, 32, 14);
    default: throw Error("Unknown drawing " + name);
  }
}
