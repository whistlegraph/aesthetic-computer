// 🖼️ A thing's flat picture, taken from its own model (2026-11-29, @jeffrey:
// "do we just infer / compute that from the original 3d model" … "every
// creature get its 2d view"). Nothing is drawn by hand and nothing second is
// kept: the KidLisp that is the thing's body is its picture too, so whatever
// is made, by a person or by the generative stack, has one, and one that moves
// as the body moves (ask again with the body's frame at another time).
//
// `vertices` are a model's triangles, 18 numbers each (three corners of
// x y z r g b). `view`: 'front' (seen from where it faces, down its z: a
// creature's face) or 'side' (seen from its right, z across: a gun's profile).
// Returns { cols, rows, pixels }: pixels is rows × cols, top row first, each
// 0xRRGGBB or -1 for nothing there. The model is fitted whole into the grid,
// its proportions kept, in the middle.
export function profile(vertices, { cols = 20, rows = 20, view = 'front' } = {}) {
  const pixels = new Int32Array(cols * rows).fill(-1), depth = new Float32Array(cols * rows).fill(-Infinity);
  const n = Math.floor(vertices.length / 18);
  if (!n) return { cols, rows, pixels };
  // (across, up, toward the eye) of a corner.
  const seen = view === 'side' ? (k) => [vertices[k + 2], vertices[k + 1], vertices[k]] : (k) => [vertices[k], vertices[k + 1], vertices[k + 2]];
  let x0 = Infinity, x1 = -Infinity, y0 = Infinity, y1 = -Infinity;
  for (let i = 0; i < n * 18; i += 6) { const [x, y] = seen(i); x0 = Math.min(x0, x); x1 = Math.max(x1, x); y0 = Math.min(y0, y); y1 = Math.max(y1, y); }
  const scale = Math.min((cols - 0.001) / Math.max(1e-6, x1 - x0), (rows - 0.001) / Math.max(1e-6, y1 - y0));
  const ox = (cols - (x1 - x0) * scale) / 2, oy = (rows - (y1 - y0) * scale) / 2;
  paintProfile({ cols, rows, pixels, depth }, vertices, k => {
    const [x, y, z] = seen(k);
    return [ox + (x - x0) * scale, oy + (y1 - y) * scale, z];
  });
  return { cols, rows, pixels };
}

const byte = v => Math.round(Math.max(0, Math.min(1, v)) * 255);
const channelAt = (v, i, a, b, c) => byte(a * v[i] + b * v[i+6] + c * v[i+12]);

// Several parts can share one pixel grid and depth buffer. Project each
// vertex into pixel coordinates, with increasing z towards the viewer.
// Smooth shading preserves a wearer's colours between the mesh vertices.
export function paintProfile({ cols, rows, pixels, depth }, vertices, project, smooth = false) {
  for (let i = 0; i + 17 < vertices.length; i += 18) {
    const p = [project(i), project(i + 6), project(i + 12)];
    const area = (p[1][0] - p[0][0]) * (p[2][1] - p[0][1]) - (p[2][0] - p[0][0]) * (p[1][1] - p[0][1]);
    if (Math.abs(area) < 1e-9) continue;
    const ink = smooth ? 0 : (byte(vertices[i+3]) << 16) | (byte(vertices[i+4]) << 8) | byte(vertices[i+5]);
    const cx0 = Math.max(0, Math.floor(Math.min(p[0][0], p[1][0], p[2][0]))), cx1 = Math.min(cols - 1, Math.floor(Math.max(p[0][0], p[1][0], p[2][0])));
    const cy0 = Math.max(0, Math.floor(Math.min(p[0][1], p[1][1], p[2][1]))), cy1 = Math.min(rows - 1, Math.floor(Math.max(p[0][1], p[1][1], p[2][1])));
    for (let cy = cy0; cy <= cy1; cy++) for (let cx = cx0; cx <= cx1; cx++) {
      const px = cx + 0.5, py = cy + 0.5;
      const a = ((p[1][0] - px) * (p[2][1] - py) - (p[2][0] - px) * (p[1][1] - py)) / area, b = ((p[2][0] - px) * (p[0][1] - py) - (p[0][0] - px) * (p[2][1] - py)) / area, c = 1 - a - b;
      if (a < -1e-6 || b < -1e-6 || c < -1e-6) continue;
      const z = a * p[0][2] + b * p[1][2] + c * p[2][2], at = cy * cols + cx;
      if (!(z > depth[at])) continue;
      depth[at] = z;
      pixels[at] = smooth
        ? (channelAt(vertices, i+3, a, b, c) << 16) | (channelAt(vertices, i+4, a, b, c) << 8) | channelAt(vertices, i+5, a, b, c)
        : ink;
    }
  }
}
