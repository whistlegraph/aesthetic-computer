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
    const output = new Uint8ClampedArray(source.length);
    for (let y = 0; y < height; y++) for (let x = 0; x < width; x++) {
      let red = 0, green = 0, blue = 0, weight = 0, samples = 0;
      for (let v = Math.max(0, y - radius); v <= Math.min(height - 1, y + radius); v++) {
        for (let u = Math.max(0, x - radius); u <= Math.min(width - 1, x + radius); u++) {
          const off = (v * width + u) * 4;
          const a = source[off + 3];
          weight += a;
          red += source[off] * a;
          green += source[off + 1] * a;
          blue += source[off + 2] * a;
          samples++;
        }
      }
      if (!weight) continue;
      const i = (y * width + x) * 4;
      output[i] = red / weight;
      output[i + 1] = green / weight;
      output[i + 2] = blue / weight;
      output[i + 3] = weight / samples;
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
