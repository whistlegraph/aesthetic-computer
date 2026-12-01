// A depth-buffered triangle sink for browsers that decline both GPU contexts.
// The projector supplies clipped geometry, vertex colours and perspective UVs.
import { OskiewarScene3D } from './engine/scene3d.mjs';

// Only one of two adjacent triangles owns pixels exactly on their common edge.
const topLeft = (x, y, winding) => y === 0 ? x * winding > 0 : y * winding < 0;

export class CanvasScene {
  constructor(canvas, options) {
    this.canvas = canvas;
    this.context = canvas.getContext('2d', { alpha: false });
    if (!this.context) throw new Error('2D canvas unavailable');
    this.scene = new OskiewarScene3D(options);
    this.scene.uvs = new Float32Array(this.scene.maxTriangles * 12);
    this.pictures = [];
  }

  resize(width, height) {
    const w = Math.max(1, Math.round(width)), h = Math.max(1, Math.round(height));
    if (this.image?.width === w && this.image.height === h) return;
    this.canvas.width = w;
    this.canvas.height = h;
    this.image = this.context.createImageData(w, h);
    this.depth = new Float32Array(w * h);
  }

  beginFrame() { this.scene.beginFrame(); }

  texture(layer, picture) {
    const { width, height } = picture;
    let pixels = picture.pixels;
    if (!pixels) {
      this.scratch ??= this.canvas.ownerDocument.createElement('canvas');
      this.scratch.width = width;
      this.scratch.height = height;
      const ctx = this.scratch.getContext('2d', { willReadFrequently: true });
      ctx.drawImage(picture, 0, 0);
      pixels = ctx.getImageData(0, 0, width, height).data;
    }
    this.pictures[layer] = { width, height, pixels };
    return width * height * 4;
  }

  present({ clear, flight = 0 }) {
    const { data, width, height } = this.image;
    const red = clear[0] * 255, green = clear[1] * 255, blue = clear[2] * 255;
    for (let p = 0; p < data.length; p += 4) {
      data[p] = red; data[p + 1] = green; data[p + 2] = blue; data[p + 3] = 255;
    }
    this.depth.fill(Infinity);
    const { vertices, uvs, triangleCount } = this.scene;
    for (let tri = 0; tri < triangleCount; tri++) {
      const a = tri * 18, b = a + 6, c = b + 6;
      const ax = (1 + vertices[a]) * width / 2, ay = (1 - vertices[a + 1]) * height / 2;
      const bx = (1 + vertices[b]) * width / 2, by = (1 - vertices[b + 1]) * height / 2;
      const cx = (1 + vertices[c]) * width / 2, cy = (1 - vertices[c + 1]) * height / 2;
      const area = (bx - ax) * (cy - ay) - (by - ay) * (cx - ax);
      if (!area) continue;
      const x0 = Math.max(0, Math.ceil(Math.min(ax, bx, cx) - 0.5));
      const x1 = Math.min(width - 1, Math.floor(Math.max(ax, bx, cx) - 0.5));
      const y0 = Math.max(0, Math.ceil(Math.min(ay, by, cy) - 0.5));
      const y1 = Math.min(height - 1, Math.floor(Math.max(ay, by, cy) - 0.5));
      const du = (by - cy) / area, dv = (cy - ay) / area;
      const winding = Math.sign(area);
      const edgeU = topLeft(cx - bx, cy - by, winding);
      const edgeV = topLeft(ax - cx, ay - cy, winding);
      const edgeW = topLeft(bx - ax, by - ay, winding);
      const uv = tri * 12, textured = vertices[a + 5] > 7.5;
      const picture = textured && this.pictures[Math.round(uvs[uv + 3])];
      const opacityMark = vertices[a + 3] > 1.5 ? Math.floor(vertices[a + 3] * 0.5 + 0.25) : 0;
      const alpha = opacityMark > 1 ? (opacityMark - 1) / 8 : opacityMark ? 0.42 : 1;
      const screenMark = vertices[a + 4] > 3.5 ? 4 : 0;
      for (let y = y0; y <= y1; y++) {
        const dy = y + 0.5 - cy, dx = x0 + 0.5 - cx;
        let u = du * dx + (cx - bx) * dy / area, v = dv * dx + (ax - cx) * dy / area;
        for (let x = x0; x <= x1; x++, u += du, v += dv) {
          const w = 1 - u - v;
          if (u < 0 || v < 0 || w < 0 || (u === 0 && !edgeU) || (v === 0 && !edgeV) || (w === 0 && !edgeW)) continue;
          const index = y * width + x;
          const z = Math.fround(u * vertices[a + 2] + v * vertices[b + 2] + w * vertices[c + 2]);
          if (z > this.depth[index]) continue;
          let r = (u * vertices[a + 3] + v * vertices[b + 3] + w * vertices[c + 3] - 2 * opacityMark) * 255;
          let g = (u * vertices[a + 4] + v * vertices[b + 4] + w * vertices[c + 4] - screenMark) * 255;
          let bl = (u * vertices[a + 5] + v * vertices[b + 5] + w * vertices[c + 5] - (textured ? 8 : 0)) * 255;
          if (picture) {
            const invZ = u * uvs[uv + 2] + v * uvs[uv + 6] + w * uvs[uv + 10];
            let s = (u * uvs[uv] + v * uvs[uv + 4] + w * uvs[uv + 8]) / invZ;
            let t = (u * uvs[uv + 1] + v * uvs[uv + 5] + w * uvs[uv + 9]) / invZ;
            if (s < -0.001 || t < -0.001 || s > 1.001 || t > 1.001) { s -= Math.floor(s); t -= Math.floor(t); }
            const col = Math.min(picture.width - 1, Math.max(0, Math.floor(s * picture.width)));
            const row = Math.min(picture.height - 1, Math.max(0, Math.floor(t * picture.height)));
            const texel = (row * picture.width + col) * 4;
            if (picture.pixels[texel + 3] < 128) continue;
            r *= picture.pixels[texel] / 255; g *= picture.pixels[texel + 1] / 255; bl *= picture.pixels[texel + 2] / 255;
          }
          this.depth[index] = z;
          const p = index * 4;
          data[p] += (r - data[p]) * alpha;
          data[p + 1] += (g - data[p + 1]) * alpha;
          data[p + 2] += (bl - data[p + 2]) * alpha;
        }
      }
    }
    if (flight > 0) this.drawFlight(flight);
    this.context.putImageData(this.image, 0, 0);
  }

  // Software lens. Project the two ends of each pin directly into the image.
  drawFlight(strength) {
    const { width, height, data } = this.image;
    const mix = Math.min(1, strength / .92);
    const cover = mix * mix * (3 - 2 * mix);
    for (let i = 0; i < this.depth.length; i++) {
      if (this.depth[i] < -.5) continue; // The HUD sits in front of the lens.
      const at = i * 4;
      data[at] += (4 - data[at]) * cover;
      data[at + 1] += (4 - data[at + 1]) * cover;
      data[at + 2] += (13 - data[at + 2]) * cover;
    }
    if (!this.pins) {
      let seed = 3571;
      const random = () => (seed = Math.imul(seed, 1664525) + 1013904223 >>> 0) / 4294967296;
      this.pins = Array.from({ length: 760 }, () => {
        const angle = random() * Math.PI * 2, span = .036 + .64 * random() ** 2;
        return { x: Math.cos(angle) * span, y: Math.sin(angle) * span, phase: random(), warm: random() > .82 };
      });
    }
    const clock = performance.now() * .00064;
    for (const pin of this.pins) {
      const z = 1 - 1.12 * ((clock + pin.phase) % 1);
      const near = height / (2 * Math.max(.001, z));
      const far = height / (2 * Math.max(.001, z + .035 + .047 * strength));
      // Stop at the edge even when the leading end has passed the eye.
      const end = Math.min(near, width / (2 * Math.abs(pin.x)), height / (2 * Math.abs(pin.y)));
      if (end < far) continue;
      const steps = Math.ceil((end - far) * Math.max(Math.abs(pin.x), Math.abs(pin.y)));
      for (let n = 0; n <= steps; n++) {
        const d = far + (end - far) * n / Math.max(1, steps);
        const x = Math.floor(width / 2 + pin.x * d), y = Math.floor(height / 2 + pin.y * d);
        if (x < 0 || x >= width || y < 0 || y >= height) continue;
        const i = y * width + x;
        if (this.depth[i] < -.5) continue;
        const tip = Math.min(1, (d - far + 1) / (near - far + 1));
        const light = cover * (.35 + .65 * tip) * Math.min(1, (1 - z) * 8);
        data[4 * i] += light * (pin.warm ? 250 : 65 + 155 * tip);
        data[4 * i + 1] += light * (pin.warm ? 120 + 90 * tip : 160 + 70 * tip);
        data[4 * i + 2] += light * (pin.warm ? 75 + 130 * tip : 250);
      }
    }
  }

  destroy() { this.pictures.length = 0; this.scratch = null; }
}
