// Adaptations of three Construct effects. Blur and Noise used editor plugins.
// Their AC equivalents are deterministic CPU filters, not pixel matches.
import { seededRandom } from "./nopaint-proposals.mjs";

function effect(slug, label, settings, renderer) {
  return Object.freeze({
    version: 1, slug, label, compatible: true, fidelity: "adapted",
    generate(ctx) {
      const parameters = Object.freeze(settings(ctx));
      const brush = Object.freeze({ slug, params: Object.freeze([]), colon: Object.freeze([]), parameters });
      return Object.freeze({ ...ctx.base, kind: slug, brush });
    },
    ...renderer,
  });
}

export const noise = effect("noise", "Noise", ({ random }) => ({
  seed: Math.floor(random() * 0x100000000), strength: Math.floor(12 + random() * 52),
}), {
  applyPixels(source, width, height, { seed, strength }) {
    const output = new Uint8ClampedArray(source);
    const random = seededRandom(seed);
    for (let i = 0; i < output.length; i += 4) {
      const grain = Math.round((random() * 2 - 1) * strength);
      if (!source[i + 3]) continue;
      for (let c = i; c < i + 3; c++) output[c] += grain;
    }
    return output;
  },
});

export const blur = effect("blur", "Blur", () => ({ radius: 1 }), {
  applyPixels(source, width, height, { radius }) {
    // A moving, alpha-weighted box. Each row enters the window once and
    // leaves once, even at the top of the blur timer's sweep.
    const output = new Uint8ClampedArray(source.length);
    const columns = new Int32Array(width * 4);
    function row(y, sign) {
      const base = y * width * 4;
      for (let x = 0; x < columns.length; x += 4) {
        const i = base + x, a = sign * source[i + 3];
        columns[x] += a * source[i];
        columns[x + 1] += a * source[i + 1];
        columns[x + 2] += a * source[i + 2];
        columns[x + 3] += a;
      }
    }
    for (let y = 0; y < Math.min(height, radius); y++) row(y, 1);
    for (let y = 0; y < height; y++) {
      if (y + radius < height) row(y + radius, 1);
      if (y > radius) row(y - radius - 1, -1);
      const rows = Math.min(y + radius + 1, height) - Math.max(y - radius, 0);
      let red = 0, green = 0, blue = 0, weight = 0;
      for (let x = -radius; x < width; x++) {
        const add = 4 * (x + radius), remove = 4 * (x - radius - 1);
        if (add < columns.length) {
          red += columns[add]; green += columns[add + 1];
          blue += columns[add + 2]; weight += columns[add + 3];
        }
        if (remove >= 0) {
          red -= columns[remove]; green -= columns[remove + 1];
          blue -= columns[remove + 2]; weight -= columns[remove + 3];
        }
        if (!weight || x < 0) continue;
        const i = (y * width + x) * 4;
        const samples = rows * (Math.min(x + radius + 1, width) - Math.max(x - radius, 0));
        output[i] = red / weight;
        output[i + 1] = green / weight;
        output[i + 2] = blue / weight;
        output[i + 3] = weight / samples;
      }
    }
    return output;
  },
});

// Keep the existing translucent Wash convention while restoring direction.
const directions = ["n", "s", "w", "e", "nw", "ne", "sw", "se"];
export const wipe = effect("wipe", "Wipe", ({ width, height, random }) => ({
  from: directions[Math.floor(random() * directions.length)], width, height, alpha: 96,
}), {
  render({ ink }, score, frame) {
    const { width, height, from, alpha } = score.brush.parameters;
    const t = .55 + .45 * Math.sin(frame / 36);
    const w = /[we]/.test(from) ? Math.ceil(width * t) : width;
    const h = /[ns]/.test(from) ? Math.ceil(height * t) : height;
    ink(...score.color.slice(0, 3), alpha).box((from.includes("e") ? width - w : 0) + (score.offsetX || 0),
      (from.includes("s") ? height - h : 0) + (score.offsetY || 0), w, h);
  },
});
